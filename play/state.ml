module Place = Formats.Place
module People = Map.Make (Int)

type move = { name : string; since : float; lasts : float; again : bool }
type errand = Stab | Lift | Board | Heal | Enter | Collect | Talk

(* What he is about to do with his hands, and what or whom to. *)
type deed =
  | Stabs of int
  | Injects of int
  | Lays of int * Place.t
  | Picks_up of int
  | Throws of Place.t

(* A uniform he has to put on is put on once nobody sees him. *)
type uniform = Without | Folded | Wanted | Worn

(* What one hides in: for how many ticks, and whether it has worked yet. *)
type cover = { under : [ `Snow | `Water ]; since : int; hidden : bool }
type cue = { sound : string; at : Place.t }
type blast = { at : Place.t; since : float }
type print = { foot : Place.t; way : float; age : float }

(* One that a soldier can follow: many others lie between it and the next. *)
type track = { whose : int; spot : Place.t; points : float; left_at : int }

(* What soldiers hear. *)
type noise = { place : Place.t; radius : float; by : int; decoy : bool }
type climb = { foot : Place.t; top : Place.t; up : bool; gone : float }

(* Where one is who has gone into a house, and what he is to do outside: those
   told in the same tick go together. *)
type order_out = { places : Place.t list; run : bool; told : int }
type stay = { house : int; spent : int; out : order_out option }

(* Bullets still to come of a burst, across where he aims. *)
type burst = {
  aim : Place.t;
  shots : int;
  left : int;
  arc : float;  (** to each side of it, in degrees *)
  every : int;  (** so many ticks *)
}

type body = {
  man : Mission.one;
  life : int;
  full : int;
  dead : bool;
  gone : bool;  (** blown up *)
  carried : bool;
  packed_by : int option;  (** folded in his knapsack *)
  folds : (int * int) option;  (** ticks until it is, and in whose *)
  mind : Mind.t option;
  round : Walk.t option;  (** where he left it *)
  bound : Place.t option;  (** where he goes instead *)
  blocked : bool;
  held : string option;
  carries : int option;
  errand : (errand * int * bool) option;  (** what, whom, and running *)
  doing : move option;
  deed : (int * deed) option;  (** ticks until it is done *)
  rest : int;  (** ticks until he can shoot again *)
  rounds : (string * int) list;  (** for those weapons that can run out *)
  owns : string list;  (** all his knapsack has room for *)
  ticks : int option;  (** left until a bomb goes off *)
  laid : int option;  (** when a bomb was, by the clock *)
  set : bool;  (** a trap that is, or a box with something in it *)
  uniform : uniform;
  plain : string;  (** the name of his pictures in his own clothes *)
  listens : (int * int) option;
      (** to whom he talks with, and for how many ticks more *)
  burst : burst option;
  wanted : bool;
  hurt : bool;  (** hit since he last thought *)
  fuse : bool;  (** explodes in the next tick *)
  burns : int option;  (** for how many ticks its explosion has gone on *)
  rides : (int * int) option;  (** a vehicle, and a seat of it from 0 *)
  legs : Ground.stage list;  (** what is left of a way over walls *)
  climbs : climb option;
  hurries : bool;  (** a vehicle that goes at its faster speed *)
  stuck : int;  (** for how many ticks a vehicle has not got on *)
  before : Place.t;  (** where he was a tick ago *)
  things : string list;  (** at hand in his knapsack *)
  uses : int;  (** left of his first-aid kit *)
  cover : cover option;
  sounds : bool;  (** a decoy that is turned on *)
  indoors : stay option;
  follows : int option;  (** the house he saw someone go into *)
  door : int;  (** a house's: how far it is open, of {!door_open} *)
  unused : int;  (** for how many ticks nobody has gone through it *)
  trod : Place.t;  (** where he left his last print *)
  noticed : (int * int) list;
      (** by whose they were, when the last track he saw was left *)
}

type outcome = Won | Lost

type t = {
  objectives : string list;
  outcome : outcome option;
  ground : Ground.t;
  bodies : body People.t;
  part : float;  (** of a tick, gone since the last whole one *)
  clock : int;
  noises : noise list;
  cues : cue list;  (** since the last {!after} *)
  heard : cue list;  (** up to its end *)
  says : (int * Voice.line) list;  (** since the last {!after}, last first *)
  said : (int * Voice.line) list;  (** up to its end, in turn *)
  blasts : blast list;
  flames : blast list;
  craters : Place.t list;
  prints : print list;  (** the newest first, as [tracks] *)
  tracks : track list;
}

type person = {
  number : int;
  one : Mission.one;
  health : float;
  alive : bool;
  move : move option;
  tool : string option;
  load : Mission.role option;
  aims_at : int option;
  aboard : bool;
  covered : bool;
  indoors : bool;
  things : string list;
  counts : (string * int) list;
}

type target = [ `Yes | `No ]

(* Every number is the original's, in docs/rules.md, unless it says that it is a
   guess. *)

let touching = 22.
let wide = 10.
let soldiers_life = 100

let life_of (man : Mission.one) =
  match man.role with
  | Vehicle { explodes = Some { shots; _ }; _ } -> Option.value shots ~default:1
  | Soldier _ | Station _
  | Vehicle { explodes = None; _ }
  | House _ | Decoy | Thing _ | Scenery ->
      soldiers_life
  | Barrel -> 1
  | Commando -> (
      match man.name with
      | "COMANDO" -> 200
      | "LANCHERO" | "ESPIA" -> 160
      | "CONDUC" | "ARTIFIC" -> 130
      | _ -> 100)

(* How far it is from a vehicle's side; 0 and less on it. *)
let off_side (vehicle : Mission.vehicle) ~at ~angle (place : Place.t) =
  let x = place.x -. (at : Place.t).x and y = place.y -. at.y in
  match vehicle.outline with
  | Round radius -> Float.hypot x y -. radius
  | Box { ahead; behind; aside } ->
      let turn = angle *. Float.pi /. 180. in
      let along = (x *. cos turn) +. (y *. sin turn) in
      let across = Float.abs ((y *. cos turn) -. (x *. sin turn)) in
      let past = Float.max (along -. ahead) (-.behind -. along) in
      let beside = across -. aside in
      if past > 0. && beside > 0. then Float.hypot past beside
      else Float.max past beside

(* Where one touches it, that way from its middle: ever nearer from far off. *)
let at_side vehicle ~at ~angle ~towards:way =
  let turn = way *. Float.pi /. 180. in
  let rec nearer far left =
    let spot =
      {
        at with
        Place.x = (at : Place.t).x +. (far *. cos turn);
        y = at.y +. (far *. sin turn);
      }
    in
    let gap = off_side vehicle ~at ~angle spot -. wide in
    if left = 0 || gap < 0.5 then spot else nearer (far -. gap) (left - 1)
  in
  nearer 250. 20

(* How far its furthest side is from its middle. *)
let girth (vehicle : Mission.vehicle) =
  match vehicle.outline with
  | Round radius -> radius
  | Box { ahead; behind; aside } -> Float.hypot (Float.max ahead behind) aside

let is_soldier body =
  match body.man.role with
  | Mission.Soldier _ -> true
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Scenery ->
      false

let is_barrel body =
  match body.man.role with
  | Mission.Barrel -> true
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Scenery ->
      false

let is_decoy body =
  match body.man.role with
  | Mission.Decoy -> true
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Thing _
  | Scenery ->
      false

let is_ours body = Mission.ours body.man
let place body = Walk.at body.man.walk
let acts body = not (body.dead || body.gone)
let there body = not (body.gone || body.carried)
let outside (body : body) = there body && Option.is_none body.indoors

let lying body =
  Option.is_some body.cover
  ||
  match body.man.gait with
  | Mission.Crawling -> true
  | Walking | Running -> false

(* At the sights of his rifle he is half as tall. *)
let stoops (body : body) =
  Option.fold body.held ~none:false ~some:(String.equal "IT_MIRILLA")

(* What he holds then, and does, no officer would. *)
let disguised (body : body) =
  match body.uniform with
  | Without | Folded | Wanted -> false
  | Worn ->
      let armed =
        List.exists
          (fun weapon -> Option.equal String.equal body.held (Some weapon))
          [ "IT_PISTOLA"; "IT_CUCHILLO"; "IT_JERINGUILLALETAL" ]
      in
      not (armed || Option.is_some body.carries || Option.is_some body.deed)

let body_of ?(things = []) ?(owns = []) (man : Mission.one) =
  let life = life_of man in
  {
    man;
    life;
    full = life;
    dead = false;
    gone = false;
    carried = false;
    packed_by = None;
    folds = None;
    mind =
      (match man.role with
      | Soldier { temper; leaves; weapon = _; patrol = _ } ->
          Some (Mind.make temper ~leaves)
      | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
      | Scenery ->
          None);
    round = None;
    bound = None;
    blocked = false;
    held = None;
    carries = None;
    errand = None;
    doing = None;
    deed = None;
    rest = 0;
    rounds = man.rounds;
    owns;
    ticks = None;
    laid = None;
    set = true;
    uniform =
      (match man.disguise with
      | Some { begins = true; _ } -> Wanted
      | Some { begins = false; _ } | None -> Without);
    plain = man.animation;
    listens = None;
    burst = None;
    wanted = false;
    hurt = false;
    fuse = false;
    burns = None;
    rides = None;
    legs = [];
    climbs = None;
    hurries = false;
    stuck = 0;
    before = Walk.at man.walk;
    things;
    uses = 6;
    cover = None;
    sounds = false;
    indoors = None;
    follows = None;
    door = 0;
    unused = 0;
    trod = Walk.at man.walk;
    noticed = [];
  }

let make ground ~objectives ?(knapsacks = []) ones =
  let items (one : Mission.one) =
    let its (name, _) = Mission.ours one && String.equal name one.name in
    Option.fold (List.find_opt its knapsacks) ~none:[] ~some:snd
  in
  let kinds items = List.map (fun (item : Mission.item) -> item.kind) items in
  let body one =
    let items = items one in
    body_of one ~owns:(kinds items)
      ~things:
        (kinds (List.filter (fun (item : Mission.item) -> item.at_hand) items))
  in
  let bodies = People.of_list (List.mapi (fun n one -> (n, body one)) ones) in
  (* Numbered after all of those, so that theirs are their places. *)
  let pack bodies (n, (one : Mission.one)) =
    match one.role with
    | Commando | Thing (Box Bombs) ->
        List.fold_left
          (fun bodies (held : Mission.one) ->
            match held.role with
            | Vehicle _ | Thing (Bomb _ | Trap) ->
                let body = body_of held in
                People.add (People.cardinal bodies)
                  { body with carried = true; packed_by = Some n }
                  bodies
            | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
            | Thing (Uniform | Box _)
            | Scenery ->
                bodies)
          bodies one.holds
    | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
    | Thing (Bomb _ | Trap | Uniform | Box (Rounds _))
    | Scenery ->
        bodies
  in
  {
    objectives;
    outcome = None;
    ground;
    bodies = List.fold_left pack bodies (List.mapi (fun n one -> (n, one)) ones);
    part = 0.;
    clock = 0;
    noises = [];
    cues = [];
    heard = [];
    says = [];
    said = [];
    blasts = [];
    flames = [];
    craters = [];
    prints = [];
    tracks = [];
  }

let ground t = t.ground
let find t n = People.find_opt n t.bodies
let change t n f = { t with bodies = People.update n (Option.map f) t.bodies }
let cue t sound at = { t with cues = { sound; at } :: t.cues }
let say t n line = { t with says = (n, line) :: t.says }

let noise t ~by place radius =
  { t with noises = { place; radius; by; decoy = false } :: t.noises }

let standing body ~angle =
  { body with man = { body.man with walk = Walk.standing (place body) ~angle } }

let still body = standing body ~angle:(Walk.angle body.man.walk)
let distance (a : Place.t) (b : Place.t) = Float.hypot (b.x -. a.x) (b.y -. a.y)

let facing (a : Place.t) (b : Place.t) =
  Float.atan2 (b.y -. a.y) (b.x -. a.x) *. 180. /. Float.pi

let towards (a : Place.t) ~angle ~far =
  let turn = angle *. Float.pi /. 180. in
  { a with x = a.x +. (far *. cos turn); y = a.y +. (far *. sin turn) }

let play name lasts body =
  { body with doing = Some { name; since = 0.; lasts; again = false } }

(* Beside him: the first of the ways round, ahead first, where there is room. *)
let beside t body =
  let from = place body in
  let ahead = Walk.angle body.man.walk in
  let ways =
    List.concat_map
      (fun n ->
        let turn = 11.25 *. float_of_int n in
        [ ahead +. turn; ahead -. turn ])
      (List.init 17 Fun.id)
  in
  List.find_map
    (fun angle ->
      let spot = towards from ~angle ~far:(2. *. wide) in
      match Ground.way t.ground ~from spot with
      | Some way ->
          let rec last = function
            | [ at ] -> Some at
            | _ :: rest -> last rest
            | [] -> None
          in
          last way
      | None -> None)
    ways

let drop t n =
  match find t n with
  | Some ({ carries = Some load; _ } as body) -> (
      match beside t body with
      | None -> t
      | Some at ->
          let t = change t n (fun body -> { body with carries = None }) in
          change t load (fun body ->
              {
                body with
                carried = false;
                before = at;
                man = { body.man with walk = Walk.standing at ~angle:0. };
              }))
  | Some { carries = None; _ } | None -> t

let ours t n =
  match find t n with
  | Some body
    when is_ours body && acts body && Option.is_none body.climbs
         && Option.is_none body.cover
         && Option.is_none body.indoors ->
      Some body
  | Some _ | None -> None

let busy body =
  Option.is_some body.deed
  ||
  match body.doing with
  | Some { name; _ } -> String.equal name "HERIDO1"
  | None -> false
