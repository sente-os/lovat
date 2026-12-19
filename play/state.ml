module Place = Formats.Place
module People = Map.Make (Int)

type move = { name : string; since : float; lasts : float; again : bool }
type errand = Stab | Lift | Board | Heal | Enter | Collect | Talk | Work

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
type torpedo = { at : Place.t; angle : float; by : int; left : float }
type print = { foot : Place.t; way : float; age : float }

(* One that a soldier can follow: many others lie between it and the next. *)
type track = { whose : int; spot : Place.t; points : float; left_at : int }

(* What soldiers hear. *)
type noise = {
  place : Place.t;
  radius : float;
  by : int;
  decoy : bool;
  danger : bool;  (** as of a shot, and not of a call *)
  blast : bool;
}

type climb = { foot : Place.t; top : Place.t; up : bool; gone : float }

(* Where one is who has gone into a house, and what he is to do outside: those
   told in the same tick go together. *)
type order_out = { places : Place.t list; run : bool; told : int }
type stay = { house : int; spent : int; out : order_out option }

(* What the gun of a vehicle is to hit: somebody, or a place. *)
type shot_at = { spot : Place.t; whom : int option }

(* Bullets still to come of a burst, across where he aims. *)
type burst = {
  aim : Place.t;
  shots : int;
  left : int;
  arc : float;  (** to each side of it, in degrees *)
  every : int;  (** so many ticks *)
  damage : int;
}

type body = {
  man : Mission.one;
  like : int option;
      (** whom he was made again from, if not there from the beginning *)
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
  drives : Walk.t option;
      (** the route he takes a vehicle on, or that it takes by itself *)
  way : string;  (** the name of the route he is on *)
  calls : (int * Route.t option) option;
      (** ticks until he comes out of the house where he waits, and his route *)
  reserve : int;  (** the soldiers left in a barracks *)
  captive : bool;
  pace : float;  (** how fast a train goes *)
  gun : float;  (** the way a vehicle's gun points *)
  aims : shot_at option;
  on : bool;  (** a switch that is, or what is open *)
  wants : bool;  (** to be so: a gate takes its time *)
  moves : int;  (** how far it is open, in ticks, or how long it has gone *)
  rings : int;  (** a telephone's, left *)
  busy_for : int;  (** ticks for which he does what his job is *)
  temper : int;  (** a dog's, or how far one is with his job *)
}

type outcome = Won | Lost

(* What the mission's rules and those in it wait for. *)
type news =
  | Event of { name : string; to_ : int option  (** if not for all *) }
  | Blown of string  (** it has begun to go *)
  | Gone of string  (** and there is nothing left of it *)
  | Boarded of string  (** by one of the player's men *)

(* Why, by the key of the words for it. *)
type verdict = { outcome : outcome; why : string }

type trip = {
  line : Mission.trip;
  ends : (Place.t * Place.t) option;
  armed : bool;
}

type t = {
  mission : Mission.t;
  submits : bool;  (** the player's men stand still when told to halt *)
  objectives : string list;
  verdict : verdict option;
  coming : (int * verdict) option;  (** ticks until that is the verdict *)
  leaving : int option;  (** ticks for which the men are driven off *)
  fired : string list;  (** the mission's own rules that happen only once *)
  news : news list;  (** of this tick, last first *)
  later : (int * string) list;  (** ticks until each event *)
  trips : trip list;
  siren : int option;  (** for how long it has sounded, if it has begun *)
  sinks : (string list * int) option;
      (** the parts of a ship that does, and the clock when it began *)
  honks : int list;  (** the vehicles that sound their horns *)
  harmed : int;  (** what the player's men have suffered *)
  belt : float;  (** how fast a mine's belt runs, and its aim *)
  belt_aim : float;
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
  torpedoes : torpedo list;  (** on their way *)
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
  gun : float option;
  worked : int;
}

type target = [ `Yes | `No ]

(* Every number is the original's, in docs/rules.md, unless it says that it is a
   guess. *)

let touching = 22.
let wide = 10.
let soldiers_life = 100

let life_of (man : Mission.one) =
  match man.role with
  | Vehicle { explodes = Some { shots; _ }; _ }
  | Device { explodes = Some { shots; _ }; _ } ->
      Option.value shots ~default:1
  | Soldier _ | Station _
  | Vehicle { explodes = None; _ }
  | House _ | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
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
  | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let is_barrel body =
  match body.man.role with
  | Mission.Barrel -> true
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let is_decoy body =
  match body.man.role with
  | Mission.Decoy -> true
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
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

let is_gun (body : body) =
  match body.man.role with
  | Vehicle { drive = Fixed _; _ } -> true
  | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let body_of ?(things = []) ?(owns = []) (man : Mission.one) =
  let life = life_of man in
  let worn =
    match man.disguise with
    | Some { begins = true; look } -> { man with animation = look }
    | Some { begins = false; _ } | None -> man
  in
  {
    man = worn;
    life;
    full = life;
    dead = false;
    gone = false;
    carried = false;
    packed_by = None;
    folds = None;
    mind =
      (match man.role with
      | Soldier { weapon = Nothing; _ } -> None
      | Soldier { temper; leaves; weapon = _; patrol = _ } ->
          Some (Mind.make temper ~leaves)
      | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          None);
    round = None;
    bound = None;
    blocked = false;
    held = None;
    carries = None;
    errand = None;
    like = None;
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
      | Some { begins = true; _ } -> Worn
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
    drives =
      (match man.role with
      | Vehicle _ when Walk.on_its_way man.walk -> Some man.walk
      | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
          None);
    way = "";
    calls = None;
    reserve =
      (match man.role with
      | House { reserve; _ } -> reserve
      | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          0);
    captive = man.captive;
    pace = 0.;
    gun = Walk.angle man.walk;
    aims = None;
    on =
      (match man.role with
      | Device { does = Switch { begins; _ }; _ } -> begins
      | Device _ | House _ | Vehicle _ | Commando | Soldier _ | Barrel
      | Station _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
          false);
    wants = false;
    moves = 0;
    rings = 0;
    busy_for = 0;
    temper = 0;
  }

let decoy at =
  {
    Mission.name = "SEGNUELO";
    animation = "SEGNUELO";
    role = Decoy;
    gait = Walking;
    run = 0.;
    walk = Walk.standing at ~angle:0.;
    watch = None;
    holds = [];
    rounds = [];
    disguise = None;
    skills = [];
    duty = Mission.at_large;
    captive = false;
    job = None;
    tip = None;
    picked = None;
  }

let gives_shock (trip : trip) = String.equal trip.line.event "ELEC"

let has_current t =
  List.exists (fun (trip : trip) -> trip.armed && gives_shock trip) t.trips

(* The cables of mission 16 hurt nobody, and nothing turns them off. *)
let has_sparks t = has_current t || not (List.exists gives_shock t.trips)

(* Every gate, barrier and bridge begins shut, and so does the ground under it. *)
let shut_all ground ones =
  List.fold_left
    (fun ground (one : Mission.one) ->
      match one.role with
      | Device { does = Petrol _; _ } -> ground
      | Device { does; _ } ->
          Option.fold (Device.part_of does) ~none:ground ~some:(fun (x, y) ->
              Option.fold (Ground.top_part ground ~x ~y) ~none:ground
                ~some:(fun at -> Ground.opened ground at ~open_:false))
      | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Wagon _ | Scenery ->
          ground)
    ground ones

let on_water (vehicle : Mission.vehicle) =
  match vehicle.drive with
  | Rowed | Launch | Submarine -> true
  | Driven _ | Tracked _ | Motorcycle | Railed _ | Cabin _ | Flown _ | Fixed _
    ->
      false

(* The files put some boats above the water they are on. *)
let floating ground body =
  match body.man.role with
  | Vehicle vehicle when on_water vehicle && Option.is_none body.drives ->
      let walk = body.man.walk in
      Option.fold
        (Ground.surface ground (Walk.at walk))
        ~none:body
        ~some:(fun at ->
          let walk = Walk.standing at ~angle:(Walk.angle walk) in
          { body with man = { body.man with walk } })
  | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      body

(* Where a vehicle's walk is its route, it stands until it takes it. *)
let parked body =
  match body.drives with
  | Some walk ->
      let walk = Walk.standing (Walk.at walk) ~angle:(Walk.angle walk) in
      { body with man = { body.man with walk } }
  | None -> body

let has_skill vehicle body =
  Option.fold vehicle.Mission.needs ~none:false ~some:(fun skill ->
      List.exists (String.equal skill) body.man.skills)

(* The file puts the men in a boat in any order: one who can steer it has its
   first seat, and gives his own to whoever had that. *)
let steered bodies =
  let riders number =
    List.filter_map
      (fun (n, body) ->
        match body.rides with
        | Some (its, seat) when Int.equal its number -> Some (n, body, seat)
        | Some _ | None -> None)
      (People.bindings bodies)
  in
  let sit n ride bodies =
    People.update n
      (Option.map (fun body -> { body with rides = Some ride }))
      bodies
  in
  People.fold
    (fun number its bodies ->
      match its.man.role with
      | Vehicle vehicle -> (
          let riders = riders number in
          let first = List.find_opt (fun (_, _, seat) -> seat = 0) riders in
          let able (_, body, _) = has_skill vehicle body in
          match (first, List.find_opt able riders) with
          | Some ((n, _, _) as one), Some (other, _, seat) when not (able one)
            ->
              bodies |> sit n (number, seat) |> sit other (number, 0)
          | Some _, (Some _ | None) | None, (Some _ | None) -> bodies)
      | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          bodies)
    bodies bodies

(* Those who begin in a house or a vehicle are in it. *)
let place_inside bodies =
  let named name =
    People.fold
      (fun n body found ->
        match (found, body.man.role) with
        | Some _, _ -> found
        | None, (House _ | Vehicle _ | Device _)
          when String.equal body.man.name name && not body.carried ->
            Some (n, body)
        | ( None,
            ( House _ | Vehicle _ | Device _ | Commando | Soldier _ | Barrel
            | Station _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ) ) ->
            None)
      bodies None
  in
  let seats = Hashtbl.create 8 in
  People.map
    (fun body ->
      match body.man.duty.inside with
      | None -> body
      | Some name -> (
          match named name with
          | None -> { body with gone = true }
          | Some (n, its) -> (
              match its.man.role with
              | Vehicle _ ->
                  let seat =
                    Option.value (Hashtbl.find_opt seats n) ~default:0
                  in
                  Hashtbl.replace seats n (seat + 1);
                  let drives =
                    if Walk.on_its_way body.man.walk then Some body.man.walk
                    else None
                  in
                  let walk =
                    Walk.standing (place its) ~angle:(Walk.angle its.man.walk)
                  in
                  {
                    body with
                    drives;
                    rides = Some (n, seat);
                    man = { body.man with walk };
                  }
              | House _ ->
                  let walk =
                    Walk.standing (place its) ~angle:(Walk.angle its.man.walk)
                  in
                  {
                    body with
                    indoors = Some { house = n; spent = 0; out = None };
                    man = { body.man with walk };
                  }
              | Device _ | Commando | Soldier _ | Barrel | Station _ | Decoy
              | Thing _ | Dog _ | Wagon _ | Scenery ->
                  body)))
    bodies

let make ground ~objectives ?(knapsacks = []) ?(mission = Mission.empty) ones =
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
            | Dog _ | Device _ | Wagon _ | Scenery ->
                bodies)
          bodies one.holds
    | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
    | Thing (Bomb _ | Trap | Uniform | Box (Rounds _))
    | Dog _ | Device _ | Wagon _ | Scenery ->
        bodies
  in
  let bodies =
    List.fold_left pack bodies (List.mapi (fun n one -> (n, one)) ones)
  in
  let ground = shut_all ground ones in
  {
    mission;
    submits = false;
    objectives;
    verdict = None;
    coming = None;
    leaving = None;
    fired = [];
    news = [];
    later = [];
    trips =
      List.map
        (fun (line : Mission.trip) ->
          { line; ends = Ground.side_near ground line.at; armed = true })
        mission.trips;
    siren = None;
    sinks = None;
    honks = [];
    harmed = 0;
    belt = 0.;
    belt_aim = 1.;
    ground;
    bodies =
      steered
        (place_inside
           (People.map (fun body -> floating ground (parked body)) bodies));
    part = 0.;
    clock = 0;
    noises = [];
    cues = [];
    heard = [];
    says = [];
    said = [];
    blasts = [];
    flames = [];
    torpedoes = [];
    craters = [];
    prints = [];
    tracks = [];
  }

let ground t = t.ground
let find t n = People.find_opt n t.bodies
let change t n f = { t with bodies = People.update n (Option.map f) t.bodies }
let cue t sound at = { t with cues = { sound; at } :: t.cues }
let say t n line = { t with says = (n, line) :: t.says }

let noise ?(danger = true) ?(blast = false) t ~by place radius =
  {
    t with
    noises = { place; radius; by; decoy = false; danger; blast } :: t.noises;
  }

let tell t news = { t with news = news :: t.news }
let send ?to_ t name = tell t (Event { name; to_ })

let by_name t name =
  People.fold
    (fun n body found ->
      match found with
      | Some _ -> found
      | None -> if String.equal body.man.name name then Some (n, body) else None)
    t.bodies None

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
    when is_ours body && acts body && (not body.captive)
         && Option.is_none body.man.job
         && Option.is_none body.climbs && Option.is_none body.cover
         && Option.is_none body.indoors ->
      Some body
  | Some _ | None -> None

let busy body =
  Option.is_some body.deed
  ||
  match body.doing with
  | Some { name; _ } -> String.equal name "HERIDO1"
  | None -> false
