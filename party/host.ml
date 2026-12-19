type to_ = All | One of int
type told = (to_ * Message.from_host) list

type player = {
  name : string option;  (** once he has said hello *)
  ready : bool;
  reached : int;
  drifted : bool;
}

module Numbers = Map.Make (Int)

type stage =
  | Gathering
  | Choosing of int
  | Playing of {
      mission : int;
      ticks : int;
      unchecked : int;  (** of them, since the last check *)
      part : float;  (** of the tick that is to come *)
      orders : Play.Command.t list;  (** for it, the last first *)
    }

type t = {
  players : player Numbers.t;
  next : int;
  leaders : int Numbers.t;  (** by the man *)
  stage : stage;
  held : string option;
  waits : string list;
  waited : float;  (** ticks in a row, for them *)
  orphans : int list;
}

let most = 6
let itself = 0

(* How often it is checked that all worlds are the same: every five seconds. *)
let between_checks = 100

(* How far behind one may be before all wait for him, and how near he has to be
   again: three seconds, and half of one. *)
let too_far = 60
let near_again = 10

(* For how long they wait before he is out: twenty seconds. *)
let too_long = 400.
let newcomer = { name = None; ready = false; reached = 0; drifted = false }

let names t =
  List.filter_map
    (fun (number, player) ->
      Option.map (fun name -> (number, name)) player.name)
    (Numbers.bindings t.players)

let name_of t number =
  Option.bind (Numbers.find_opt number t.players) (fun player -> player.name)

let players t = (All, Message.Players (names t))
let leaders t = (All, Message.Leaders (Numbers.bindings t.leaders))

let make ~name =
  let t =
    {
      players = Numbers.singleton itself { newcomer with name = Some name };
      next = itself + 1;
      leaders = Numbers.empty;
      stage = Gathering;
      held = None;
      waits = [];
      waited = 0.;
      orphans = [];
    }
  in
  (t, [ (One itself, Message.Welcome { you = itself }); players t ])

let came t =
  ( { t with players = Numbers.add t.next newcomer t.players; next = t.next + 1 },
    t.next )

let change t number f =
  { t with players = Numbers.update number (Option.map f) t.players }

let mission t =
  match t.stage with
  | Gathering -> None
  | Choosing mission | Playing { mission; _ } -> Some mission

let hello t number ~version ~name =
  let refused why = (t, [ (One number, Message.Refused why) ]) in
  let taken = List.exists (fun (_, other) -> String.equal other name) in
  match t.stage with
  | (Gathering | Choosing _ | Playing _) when version <> Message.version ->
      refused Other_version
  | Playing _ -> refused Started
  | (Gathering | Choosing _) when List.length (names t) >= most -> refused Full
  | (Gathering | Choosing _) when taken (names t) -> refused Name_in_use
  | Gathering | Choosing _ ->
      let t =
        change t number (fun player -> { player with name = Some name })
      in
      ( t,
        [
          (One number, Welcome { you = number });
          players t;
          (One number, Mission (mission t));
          leaders t;
        ] )

let lead t number ~man ~on =
  let t =
    match Numbers.find_opt man t.leaders with
    | None when on -> { t with leaders = Numbers.add man number t.leaders }
    | Some leader when leader = number && not on ->
        { t with leaders = Numbers.remove man t.leaders }
    | Some _ | None -> t
  in
  let was = List.length t.orphans in
  let t =
    {
      t with
      orphans =
        List.filter (fun man -> not (Numbers.mem man t.leaders)) t.orphans;
    }
  in
  ( t,
    leaders t
    ::
    (if List.length t.orphans = was then []
     else [ (All, Message.Orphans t.orphans) ]) )

(* Only by who leads all of those it is for. *)
let order t number command =
  let leads man =
    Option.equal Int.equal (Numbers.find_opt man t.leaders) (Some number)
  in
  match t.stage with
  | Playing playing
    when Option.is_none t.held && List.for_all leads (Play.Command.who command)
    ->
      {
        t with
        stage = Playing { playing with orders = command :: playing.orders };
      }
  | Playing _ | Gathering | Choosing _ -> t

let hold t number =
  let held =
    match (t.held, t.stage) with
    | None, Playing _ -> name_of t number
    | Some _, _ | None, (Gathering | Choosing _) -> None
  in
  ({ t with held }, [ (All, Message.Held held) ])

let heard t number (message : Message.from_guest) =
  match (message, name_of t number) with
  | Hello { version; name }, None -> hello t number ~version ~name
  | Hello _, Some _ -> (t, [])
  | (Ready | Lead _ | Order _ | Hold | Reached _ | Drifted), None -> (t, [])
  | Ready, Some _ ->
      (change t number (fun player -> { player with ready = true }), [])
  | Lead { man; on }, Some _ -> lead t number ~man ~on
  | Order command, Some _ -> (order t number command, [])
  | Hold, Some _ -> hold t number
  | Reached tick, Some _ ->
      (change t number (fun player -> { player with reached = tick }), [])
  | Drifted, Some _ ->
      (change t number (fun player -> { player with drifted = true }), [])

let left t number =
  let was_player = Option.is_some (name_of t number) in
  let his, leaders_left =
    Numbers.partition (fun _ leader -> leader = number) t.leaders
  in
  let orphans =
    match t.stage with
    | Playing _ -> List.map fst (Numbers.bindings his) @ t.orphans
    | Gathering | Choosing _ -> []
  in
  let t =
    {
      t with
      players = Numbers.remove number t.players;
      leaders = leaders_left;
      orphans;
    }
  in
  ( t,
    if was_player then [ players t; leaders t; (All, Message.Orphans orphans) ]
    else [] )

let choose t mission =
  let t =
    {
      t with
      leaders = Numbers.empty;
      stage =
        Option.fold mission ~none:Gathering ~some:(fun number ->
            Choosing number);
      players =
        Numbers.map (fun player -> { player with ready = false }) t.players;
      held = None;
      waits = [];
      waited = 0.;
      orphans = [];
    }
  in
  (t, [ (All, Message.Mission mission); leaders t ])

type unready = Nothing_chosen | Alone | Loading | Not_all_led | Idle

let ready t ~men =
  let playing =
    Numbers.filter (fun _ player -> Option.is_some player.name) t.players
  in
  let leads number _ =
    Numbers.exists (fun _ leader -> leader = number) t.leaders
  in
  if Option.is_none (mission t) then Error Nothing_chosen
  else if Numbers.cardinal playing < 2 then Error Alone
  else if not (Numbers.for_all (fun _ player -> player.ready) playing) then
    Error Loading
  else if not (List.for_all (fun man -> Numbers.mem man t.leaders) men) then
    Error Not_all_led
  else if not (Numbers.for_all leads playing) then Error Idle
  else Ok ()

let begin_ t ~halts ~state =
  match mission t with
  | None -> (t, [])
  | Some mission ->
      ( {
          t with
          stage =
            Playing
              { mission; ticks = 0; unchecked = 0; part = 0.; orders = [] };
          players =
            Numbers.map
              (fun player -> { player with reached = 0; drifted = false })
              t.players;
          held = None;
          waits = [];
          waited = 0.;
        },
        [ (All, Message.Begin { halts; state }) ] )

(* Those all wait for: whoever is too far behind, until he is near again. *)
let waiting t ~ticks =
  List.filter
    (fun (number, name) ->
      let behind =
        Option.fold (Numbers.find_opt number t.players) ~none:0
          ~some:(fun player -> ticks - player.reached)
      in
      let already = List.exists (String.equal name) t.waits in
      number <> itself && behind > if already then near_again else too_far)
    (names t)
  |> List.map snd

(* To those who say that theirs is another, the whole world. *)
let set_right t ~state =
  let drifted = Numbers.filter (fun _ player -> player.drifted) t.players in
  if Numbers.is_empty drifted then (t, [])
  else
    let now = state () in
    ( {
        t with
        players =
          Numbers.map (fun player -> { player with drifted = false }) t.players;
      },
      List.map
        (fun (number, _) -> (One number, Message.State now))
        (Numbers.bindings drifted) )

(* Those all have waited for. *)
let send_off t =
  let late (_, name) = List.exists (String.equal name) t.waits in
  List.fold_left
    (fun (t, told) (number, _) ->
      let t, news = left t number in
      (t, told @ ((One number, Message.Refused Too_slow) :: news)))
    (t, [])
    (List.filter late (names t))

let others t = List.filter (fun (number, _) -> number <> itself) (names t)

let rec after t passed ~men ~state =
  match t.stage with
  | Gathering | Choosing _ -> (t, [])
  | Playing { mission; ticks; unchecked; part; orders } ->
      let t, right = set_right t ~state in
      let waits = waiting t ~ticks in
      let told_waits =
        if List.equal String.equal waits t.waits then []
        else [ (All, Message.Waits_for waits) ]
      in
      let waited =
        if List.is_empty waits || Option.is_some t.held then 0.
        else t.waited +. passed
      in
      let t = { t with waits; waited } in
      let is_led_by_none man = List.exists (Int.equal man) t.orphans in
      if waited > too_long then
        let t, gone = send_off { t with waited = 0. } in
        let t, rest = after t 0. ~men ~state in
        (t, right @ told_waits @ gone @ rest)
      else if
        Option.is_some t.held
        || (not (List.is_empty waits))
        || List.exists is_led_by_none men
      then (t, right @ told_waits)
      else
        let part = part +. passed in
        let count = Float.to_int part in
        let checks = count > 0 && unchecked >= between_checks in
        (* Between the last tick told and the next, where the state is of. *)
        let check =
          if checks && not (List.is_empty (others t)) then
            let sum = Message.digest (state ()) in
            List.map
              (fun (number, _) -> (One number, Message.Check sum))
              (others t)
          else []
        in
        let beat =
          List.init count (fun n ->
              (All, Message.Tick (if n = 0 then List.rev orders else [])))
        in
        let stage =
          Playing
            {
              mission;
              ticks = ticks + count;
              unchecked = (if checks then count else unchecked + count);
              part = part -. float_of_int count;
              orders = (if count = 0 then orders else []);
            }
        in
        ({ t with stage }, right @ told_waits @ check @ beat)
