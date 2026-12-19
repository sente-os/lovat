module World = Play.World

type stage =
  | Outside
  | Refused of Message.refusal
  | Gathering
  | Choosing of int
  | Playing of int

type t = {
  patience : int;
  stage : stage;
  me : int option;
  players : (int * string) list;
  leaders : (int * int) list;
  held : string option;
  waits_for : string list;
  orphans : int list;
  first : World.t option;  (** the mission as it begins *)
  world : World.t option;  (** after the last tick *)
  ticks : int;
  due : float;  (** how much of the next tick has gone by *)
  waiting : Message.from_host list;  (** not gone by yet, the last first *)
  anew : bool;
}

let make ~patience =
  {
    patience;
    stage = Outside;
    me = None;
    players = [];
    leaders = [];
    held = None;
    waits_for = [];
    orphans = [];
    first = None;
    world = None;
    ticks = 0;
    due = 0.;
    waiting = [];
    anew = false;
  }

let hello ~name = Message.Hello { version = Message.version; name }
let stage t = t.stage

let to_load t =
  match (t.stage, t.first) with
  | Choosing mission, None -> Some mission
  | Choosing _, Some _ | (Outside | Refused _ | Gathering | Playing _), _ ->
      None

let me t = t.me
let players t = t.players
let held t = t.held
let waits_for t = t.waits_for
let orphans t = t.orphans

let leader t man =
  Option.bind (List.assoc_opt man t.leaders) (fun number ->
      List.assoc_opt number t.players)

let mine t =
  List.filter_map
    (fun (man, leader) ->
      if Option.equal Int.equal (Some leader) t.me then Some man else None)
    t.leaders

let no_mission t =
  { t with first = None; world = None; waiting = []; orphans = [] }

let begun t ~halts ~state =
  let first = Option.map (fun first -> World.submitting first halts) t.first in
  let world =
    Option.map
      (fun first ->
        Option.value ~default:first
          (Option.bind state (fun state -> World.read state ~from:first)))
      first
  in
  let mission =
    match t.stage with
    | Choosing mission | Playing mission -> Some mission
    | Outside | Refused _ | Gathering -> None
  in
  match (world, mission) with
  | Some _, Some mission ->
      {
        t with
        stage = Playing mission;
        first;
        world;
        ticks = 0;
        due = 0.;
        waiting = [];
        held = None;
        waits_for = [];
        anew = true;
      }
  | Some _, None | None, _ -> t

let told t (message : Message.from_host) =
  match message with
  | Welcome { you } -> { t with me = Some you; stage = Gathering }
  | Refused why -> { t with stage = Refused why }
  | Players players -> { t with players }
  | Mission None -> no_mission { t with stage = Gathering }
  | Mission (Some mission) -> no_mission { t with stage = Choosing mission }
  | Leaders leaders -> { t with leaders }
  | Begin { halts; state } -> begun t ~halts ~state
  | Tick _ | Check _ | State _ -> { t with waiting = message :: t.waiting }
  | Held held -> { t with held }
  | Waits_for waits_for -> { t with waits_for }
  | Orphans orphans -> { t with orphans }

let loaded t first = ({ t with first = Some first }, Message.Ready)
let world t = t.world

let state t =
  match (t.first, t.world) with
  | Some first, Some world -> World.write world ~from:first
  | Some _, None | None, _ -> Play.Form.List []

type gone_by = {
  world : World.t;
  cues : World.cue list;
  said : (int * Play.Voice.line) list;
  anew : bool;
  tells : Message.from_guest list;
}

(* How often he says how far he is: twice a second. *)
let between_words = 10

let is_tick = function
  | Message.Tick _ -> true
  | Welcome _ | Refused _ | Players _ | Mission _ | Leaders _ | Begin _
  | Check _ | State _ | Held _ | Waits_for _ | Orphans _ ->
      false

let after t passed =
  match (t.first, t.world) with
  | None, _ | _, None -> (t, None)
  | Some first, Some world ->
      (* Through what waits, the first of it first. *)
      let rec go t by = function
        | [] -> (t, by, [])
        | Message.Tick orders :: rest as all ->
            let behind = List.length (List.filter is_tick rest) in
            if t.due < 1. && behind < t.patience then (t, by, all)
            else
              let world =
                World.after 1.
                  (List.fold_left Play.Command.carry_out by.world orders)
              in
              let ticks = t.ticks + 1 in
              let tells =
                if ticks mod between_words = 0 then
                  Message.Reached ticks :: by.tells
                else by.tells
              in
              go
                { t with ticks; due = Float.max 0. (t.due -. 1.) }
                {
                  by with
                  world;
                  cues = by.cues @ World.cues world;
                  said = by.said @ World.said world;
                  tells;
                }
                rest
        | Check sum :: rest ->
            let same =
              String.equal sum
                (Message.digest (World.write by.world ~from:first))
            in
            go t
              (if same then by
               else { by with tells = Message.Drifted :: by.tells })
              rest
        | State now :: rest ->
            let world =
              Option.value (World.read now ~from:first) ~default:by.world
            in
            go t { by with world } rest
        | ( Welcome _ | Refused _ | Players _ | Mission _ | Leaders _ | Begin _
          | Held _ | Waits_for _ | Orphans _ )
          :: rest ->
            go t by rest
      in
      let stopped = Option.is_some t.held || not (List.is_empty t.waits_for) in
      (* What was told before they stopped still goes by. *)
      let t =
        if stopped && not (List.exists is_tick t.waiting) then t
        else { t with due = t.due +. passed }
      in
      let t, by, waiting =
        go t
          { world; cues = []; said = []; anew = t.anew; tells = [] }
          (List.rev t.waiting)
      in
      (* With no tick to come yet, he stands where it would begin. *)
      let due = Float.min t.due 1. in
      let t =
        { t with world = Some by.world; due; waiting = List.rev waiting }
      in
      let shown =
        if due <= 0. then by.world
        else World.after (Float.min due 0.99) by.world
      in
      ( { t with anew = false },
        Some { by with world = shown; tells = List.rev by.tells } )
