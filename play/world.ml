module Place = Formats.Place
module People = Map.Make (Int)

type move = { name : string; since : float; lasts : float; again : bool }
type errand = Stab | Lift | Board | Heal | Enter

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
  blow : (int * int) option;  (** ticks until a knife's lands, and on whom *)
  rest : int;  (** ticks until he can shoot again *)
  rounds : int;  (** for a machine gun of the player's *)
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
}

type target = [ `Yes | `No ]

(* Every number is the original's, in docs/rules.md, unless it says that it is a
   guess. *)

let touching = 22.
let wide = 10.
let soldiers_life = 100

let life_of (man : Mission.one) =
  match man.role with
  | Vehicle { explodes = Some { shots; _ }; _ } -> shots
  | Soldier _ | Station _
  | Vehicle { explodes = None; _ }
  | House _ | Decoy | Scenery ->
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
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
      false

let is_barrel body =
  match body.man.role with
  | Mission.Barrel -> true
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
      false

let is_decoy body =
  match body.man.role with
  | Mission.Decoy -> true
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Scenery ->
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

let body_of ?(things = []) (man : Mission.one) =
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
      | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
          None);
    round = None;
    bound = None;
    blocked = false;
    held = None;
    carries = None;
    errand = None;
    doing = None;
    blow = None;
    rest = 0;
    rounds = 100;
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
  let things (one : Mission.one) =
    let its (name, _) = Mission.ours one && String.equal name one.name in
    match List.find_opt its knapsacks with
    | None -> []
    | Some (_, items) ->
        List.filter_map
          (fun (item : Mission.item) ->
            if item.at_hand then Some item.kind else None)
          items
  in
  let bodies =
    People.of_list
      (List.mapi (fun n one -> (n, body_of one ~things:(things one))) ones)
  in
  (* Numbered after all of those, so that theirs are their places. *)
  let pack bodies (n, (one : Mission.one)) =
    match one.role with
    | Commando ->
        List.fold_left
          (fun bodies (held : Mission.one) ->
            match held.role with
            | Vehicle _ ->
                let body = body_of held in
                People.add (People.cardinal bodies)
                  { body with carried = true; packed_by = Some n }
                  bodies
            | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
            | Scenery ->
                bodies)
          bodies one.holds
    | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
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

(* How one is hurt. What a barrel stands, by it. *)
type harm = Bullet | Blade | Harpoon | Blast | Crushed

(* The vehicle whose roof is over him. *)
let shelter t body =
  Option.bind body.rides (fun (number, _) ->
      match find t number with
      | Some { man = { role = Vehicle { covered = true; _ }; _ }; _ } ->
          Some number
      | Some _ | None -> None)

let rec hit ?(indoors = false) t n ~damage harm =
  match find t n with
  (* What would hit him hits what he is in. *)
  | Some body when (not indoors) && Option.is_some (shelter t body) ->
      Option.fold (shelter t body) ~none:t ~some:(fun number ->
          hit t number ~damage harm)
  | Some body when (outside body || (there body && indoors)) && not body.dead
    -> (
      match body.man.role with
      | Vehicle { explodes = None; _ } ->
          let empty =
            not
              (People.exists
                 (fun _ (body : body) ->
                   match body.rides with
                   | Some (its, _) -> Int.equal its n && acts body
                   | None -> false)
                 t.bodies)
          in
          if empty then
            change t n (fun body ->
                {
                  (play "PINCHAR" Float.infinity body) with
                  dead = true;
                  bound = None;
                  burns = Some 0;
                })
          else t
      | House _ | Decoy | Scenery -> t
      | Vehicle { explodes = Some _; _ } -> (
          match harm with
          | Blast | Crushed ->
              change t n (fun body -> { body with fuse = true })
          | Bullet ->
              change t n (fun body ->
                  let life = Int.max 0 (body.life - 1) in
                  { body with life; fuse = life = 0 })
          | Blade | Harpoon -> t)
      | Station _ -> (
          match (harm, body.burns) with
          | Blast, None ->
              change t n (fun body -> { body with fuse = true; burns = Some 0 })
          | Blast, Some _ | (Bullet | Blade | Harpoon | Crushed), _ -> t)
      | Barrel -> (
          match harm with
          | Bullet | Blast -> change t n (fun body -> { body with fuse = true })
          | Blade | Harpoon | Crushed -> t)
      | Commando | Soldier _ ->
          let at = place body in
          let t = drop t n in
          let left = body.life - damage in
          let ours = is_ours body in
          let say t line = if ours then say t n line else t in
          if left > 0 then
            let cry t = if ours then say t Voice.Hurt else cue t "HERIDO" at in
            cry
              (change t n (fun body ->
                   let body =
                     if is_ours body then
                       {
                         (still body) with
                         errand = None;
                         legs = [];
                         cover =
                           (match body.cover with
                           | Some { under = `Snow; _ } | None -> None
                           | Some { under = `Water; _ } -> body.cover);
                       }
                     else body
                   in
                   let body = { body with life = left; hurt = true } in
                   if lying body then body else play "HERIDO1" 5. body))
          else
            let fall =
              if (n + t.clock) mod 2 = 0 then "MUERTE1" else "MUERTE2"
            in
            cue
              (change (say t Voice.Dies) n (fun body ->
                   {
                     (play fall Float.infinity (still body)) with
                     life = 0;
                     dead = true;
                     mind = None;
                     round = None;
                     errand = None;
                     blow = None;
                     burst = None;
                     held = None;
                     cover = None;
                   }))
              (match harm with
              | Blade -> "MUERCUCH"
              | Bullet | Harpoon | Blast | Crushed -> "MUERTE")
              at)
  | Some _ | None -> t

let tall body =
  match body.man.role with
  | Mission.Barrel -> 20.
  | (Commando | Soldier _) when body.dead || lying body -> 5.
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
      40.

(* From its middle to the side that looks at a place. *)
let width body ~from =
  match body.man.role with
  | Mission.Vehicle vehicle ->
      let at = place body in
      let angle = Walk.angle body.man.walk in
      distance at from -. Float.max 0. (off_side vehicle ~at ~angle from)
  | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Scenery ->
      wide

(* From a blast, which begins 40 up, to the top of one's nearest side. *)
let reached t at body =
  let goal = place body in
  let far = distance at goal in
  let wide = width body ~from:at in
  let goal =
    if far <= wide then at else towards goal ~angle:(facing goal at) ~far:wide
  in
  Ground.reached t.ground
    ~from:{ at with z = at.z +. 40. }
    { goal with z = (place body).z +. tall body }

(* Whatever stands in a blast, unless the ground shelters it. *)
let blast t n at ~radius ~damage =
  let t = noise (cue t "EXPLO1" at) ~by:n at 1200. in
  let t = { t with blasts = { at; since = 0. } :: t.blasts } in
  People.fold
    (fun other body t ->
      if
        other <> n && outside body
        && distance at (place body) <= radius +. width body ~from:at
        && reached t at body
      then hit t other ~damage Blast
      else t)
    t.bodies t

let within t house =
  List.filter_map
    (fun (n, (body : body)) ->
      match body.indoors with
      | Some stay when Int.equal stay.house house && acts body -> Some (n, body)
      | Some _ | None -> None)
    (People.bindings t.bodies)

(* A house goes with the building it is the door of, and with all in it. *)
let bring_down t ~building =
  People.fold
    (fun house body t ->
      match body.man.role with
      | Mission.House { building = Some its; _ } when String.equal its building
        ->
          List.fold_left
            (fun t (n, _) -> hit t n ~indoors:true ~damage:20000 Blast)
            (change t house (fun body -> { body with gone = true }))
            (within t house)
      | House _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | Decoy
      | Scenery ->
          t)
    t.bodies t

(* Everyone in it dies, and its wreck stays. *)
let wreck t n =
  let t =
    People.fold
      (fun rider (body : body) t ->
        match body.rides with
        | Some (its, _) when Int.equal its n && acts body ->
            hit t rider ~indoors:true ~damage:20000 Blast
        | Some _ | None -> t)
      t.bodies t
  in
  change t n (fun body ->
      { body with dead = true; bound = None; burns = Some 0 })

let explode t n body =
  let at = place body in
  let t = change t n (fun body -> { body with fuse = false }) in
  match body.man.role with
  | Mission.Vehicle { explodes = Some { reach; harm; _ }; _ } ->
      blast (wreck t n) n at ~radius:reach ~damage:harm
  | Station { radius; damage; _ } ->
      blast (bring_down t ~building:body.man.name) n at ~radius ~damage
  | Barrel | Commando | Soldier _
  | Vehicle { explodes = None; _ }
  | House _ | Decoy | Scenery ->
      let t = change t n (fun body -> { body with gone = true }) in
      let t =
        if Ground.afloat t.ground at then t
        else { t with craters = at :: t.craters }
      in
      blast t n at ~radius:100. ~damage:20000

(* {1 The player's men} *)

let refuse t n =
  match find t n with
  | Some body -> say (cue t "NODISP" (place body)) n Voice.Refuses
  | None -> t

(* He answers the first click of two alone. *)
let answer t n ~run line = if run then t else say t n line
let pistol = "IT_PISTOLA"
let machine_gun = "IT_METRALLETA"
let harpoon = "IT_ARPON"
let knife = "IT_CUCHILLO"
let hand = "IT_MANO"

type gun = { range : float; draw : string; shot : string; after : int }

let gun tool =
  if String.equal tool pistol then
    Some
      {
        range = 300.;
        draw = "DESENFUNDAPISTOLA";
        shot = "DISPARAPISTOLA";
        after = 1;
      }
  else if String.equal tool machine_gun then
    Some
      {
        range = 400.;
        draw = "DESENFUNDAMETRALLETA";
        shot = "DISPARAMETRALLETA";
        after = 10;
      }
  else if String.equal tool harpoon then
    Some
      {
        range = 200.;
        draw = "DESENFUNDAARPON";
        shot = "DISPARAARPON";
        after = 60;
      }
  else None

(* How long he draws: four to six ticks, by the man. *)
let drawing = 5

let ours t n =
  match find t n with
  | Some body
    when is_ours body && acts body && Option.is_none body.climbs
         && Option.is_none body.cover
         && Option.is_none body.indoors ->
      Some body
  | Some _ | None -> None

let busy body =
  Option.is_some body.blow
  ||
  match body.doing with
  | Some { name; _ } -> String.equal name "HERIDO1"
  | None -> false

(* The green beret alone climbs, and with nothing in his arms. *)
let climber body =
  String.equal body.man.name "COMANDO" && Option.is_none body.carries

(* Over walls, where there is no other way. *)
let legs_to t body places =
  let from = place body in
  if
    climber body
    && not
         (List.exists
            (fun goal -> Option.is_some (Ground.way t.ground ~from goal))
            places)
  then
    Option.value
      (List.find_map (Ground.way_over t.ground ~from) places)
      ~default:[]
  else []

let walk t numbers ~run places =
  let men =
    List.filter_map
      (fun n -> Option.map (fun body -> (n, body)) (ours t n))
      numbers
  in
  let told =
    Order.go_together t.ground ~run places
      (List.map (fun (_, body) -> body.man) men)
  in
  List.fold_left2
    (fun t (n, _) (man : Mission.one) ->
      change t n (fun body ->
          (* With a load he never runs. *)
          let man =
            match (man.gait, body.carries) with
            | Running, Some _ ->
                { man with gait = Walking; walk = Walk.at_speed 2.5 man.walk }
            | (Running | Walking | Crawling), _ -> man
          in
          { body with man; errand = None; legs = legs_to t body places }))
    t men told

(* {2 In a vehicle} *)

let riders t vehicle =
  List.filter_map
    (fun (n, body) ->
      match body.rides with
      | Some (its, seat) when Int.equal its vehicle && acts body ->
          Some (n, seat)
      | Some _ | None -> None)
    (People.bindings t.bodies)

(* The marine alone rows, and the driver alone drives. *)
let can_drive body (vehicle : Mission.vehicle) =
  match vehicle.drive with
  | Rowed -> String.equal body.man.name "LANCHERO"
  | Driven _ -> String.equal body.man.name "CONDUC"

let driver t number vehicle =
  List.find_map
    (fun (n, seat) ->
      match find t n with
      | Some body when seat = 0 && can_drive body vehicle -> Some n
      | Some _ | None -> None)
    (riders t number)

let seated (its : body) (seat : Mission.seat) =
  let angle = Walk.angle its.man.walk in
  let at = towards (place its) ~angle ~far:seat.ahead in
  Walk.standing (towards at ~angle:(angle +. 90.) ~far:seat.aside) ~angle

(* One who can drive it sits first, and whoever sat there moves. *)
let board t n ~vehicle:number =
  match (find t n, find t number) with
  | Some body, Some ({ man = { role = Vehicle vehicle; _ }; _ } as its)
    when acts its -> (
      let seats = vehicle.seats in
      let taken = List.map snd (riders t number) in
      let free =
        List.filter
          (fun seat -> not (List.exists (Int.equal seat) taken))
          (List.init (List.length seats) Fun.id)
      in
      let sit t n seat =
        match List.nth_opt seats seat with
        | None -> t
        | Some where ->
            change t n (fun body ->
                let man =
                  { body.man with gait = Walking; walk = seated its where }
                in
                { body with man; rides = Some (number, seat); errand = None })
      in
      match (free, driver t number vehicle) with
      | [], _ -> t
      | free, None when can_drive body vehicle -> (
          match List.find_opt (fun (_, seat) -> seat = 0) (riders t number) with
          | Some (first, _) ->
              let last = List.fold_left Int.max 0 free in
              sit (sit t first last) n 0
          | None -> sit t n 0)
      | free, (Some _ | None) ->
          let later = List.filter (fun seat -> seat > 0) free in
          sit t n (match later with seat :: _ -> seat | [] -> 0))
  | _, _ -> t

(* Where he can get out of it, on the way to one of those places if there are
   any: his seat's own way first, then all round. *)
let ashore t body its vehicle (seat : Mission.seat) ~towards:goals =
  let from = place its and ahead = Walk.angle its.man.walk in
  let radius = girth vehicle in
  let out angle =
    let spot = towards from ~angle ~far:((2. *. wide) +. radius) in
    Option.bind (Ground.stands t.ground spot ~step:35.) (fun spot ->
        let man = { body.man with walk = Walk.standing spot ~angle } in
        let there goal =
          distance spot goal <= 1.
          || Option.is_some (Ground.way t.ground ~from:spot goal)
        in
        if List.is_empty goals || List.exists there goals then Some man
        else None)
  in
  List.find_map
    (fun n -> out (ahead +. seat.out +. (3. *. float_of_int n)))
    (List.init 120 Fun.id)

let set_out t number at ~run =
  change t number (fun body ->
      { body with bound = Some at; hurries = run; stuck = 0 })

let vehicle_of t body =
  Option.bind body.rides (fun (number, seat) ->
      match find t number with
      | Some ({ man = { role = Vehicle vehicle; _ }; _ } as its) ->
          Option.map
            (fun seat -> (number, its, vehicle, seat))
            (List.nth_opt vehicle.seats seat)
      | Some _ | None -> None)

(* None gets out of one that goes. *)
let get_out t n ~towards =
  match find t n with
  | None -> None
  | Some body -> (
      match vehicle_of t body with
      | Some (_, ({ bound = None; _ } as its), vehicle, seat) ->
          Option.map
            (fun man ->
              change t n (fun body -> { body with man; rides = None }))
            (ashore t body its vehicle seat ~towards)
      | Some (_, { bound = Some _; _ }, _, _) | None -> None)

(* Out of a boat he gets where he can walk on from there, unless he is to row
   it. On land a click is for whoever drives. *)
let go_by_vehicle t n ~run ~water places =
  match Option.bind (find t n) (vehicle_of t) with
  | None -> t
  | Some (number, _, vehicle, _) -> (
      let out =
        match (vehicle.drive, places) with
        | Rowed, _ :: _ -> get_out t n ~towards:places
        | Rowed, [] | Driven _, _ -> None
      in
      match (out, Option.to_list water @ places) with
      | Some t, _ -> walk t [ n ] ~run places
      | None, at :: _
        when Option.equal Int.equal (driver t number vehicle) (Some n) ->
          set_out t number at ~run
      | None, _ -> t)

(* On a wall he goes on to its end first, and from there. *)
let go_from_wall t n places =
  match find t n with
  | Some { climbs = Some { foot; top; up; _ }; dead = false; _ } ->
      let from = if up then top else foot in
      let legs =
        Option.value
          (List.find_map (Ground.way_over t.ground ~from) places)
          ~default:[]
      in
      change t n (fun body -> { body with legs; errand = None })
  | Some _ | None -> t

(* A diver goes straight, and no further than the water. *)
let dives t n =
  match find t n with
  | Some { cover = Some { under = `Water; _ }; dead = false; _ } -> true
  | Some _ | None -> false

let dive_to t n at =
  change t n (fun body -> { body with bound = Some at; errand = None })

(* {2 In a house} *)

let door_open = 6
let room_for = 20

(* Where one stands to go in, and comes out: in the doorway, or beside it where
   nobody can stand in it. *)
let doorsteps t house =
  let at = place house in
  List.filter_map
    (fun spot -> Ground.stands t.ground spot ~step:35.)
    (at
    :: List.init 24 (fun n ->
        towards at ~angle:(15. *. float_of_int n) ~far:(2. *. wide)))

let order_out t numbers ~run places =
  List.fold_left
    (fun t n ->
      change t n (fun body ->
          match body.indoors with
          | Some stay when not (List.is_empty places) ->
              let out = Some { places; run; told = t.clock } in
              { body with indoors = Some { stay with out } }
          | Some _ | None -> body))
    t numbers

let go_in t n ~house =
  match find t house with
  | Some its when List.length (within t house) < room_for ->
      change t n (fun body ->
          let angle = facing (place body) (place its) in
          {
            body with
            man =
              {
                (Order.stand_up body.man) with
                walk = Walk.standing (place its) ~angle;
              };
            errand = None;
            legs = [];
            bound = None;
            indoors = Some { house; spent = 0; out = None };
          })
  | Some _ | None -> change t n (fun body -> { body with errand = None })

(* On the step from which he can get where he is to go. *)
let come_outside t n house ~places =
  let steps = doorsteps t house in
  let leads step =
    List.exists
      (fun goal -> Option.is_some (Ground.way t.ground ~from:step goal))
      places
  in
  let step =
    match (List.find_opt leads steps, steps) with
    | Some step, _ | None, step :: _ -> step
    | None, [] -> place house
  in
  change t n (fun body ->
      let angle = Walk.angle body.man.walk +. 180. in
      {
        body with
        man = { body.man with walk = Walk.standing step ~angle };
        before = step;
        indoors = None;
        follows = None;
      })

let sent t numbers ~run ~water places =
  let t = order_out t numbers ~run places in
  let t =
    match water with
    | Some at ->
        List.fold_left
          (fun t n -> if dives t n then dive_to t n at else t)
          t numbers
    | None -> t
  in
  let t = List.fold_left (fun t n -> go_from_wall t n places) t numbers in
  let rides n =
    match find t n with
    | Some { rides = Some _; _ } -> true
    | Some { rides = None; _ } | None -> false
  in
  let aboard, afoot = List.partition rides numbers in
  let aboard = List.filter (fun n -> Option.is_some (ours t n)) aboard in
  List.fold_left
    (fun t n -> go_by_vehicle t n ~run ~water places)
    (walk t afoot ~run places) aboard

(* Whether he is on his way, or there already. *)
let obeys t n ~water places =
  match find t n with
  | None -> false
  | Some body -> (
      match (body.indoors, body.rides) with
      | Some stay, _ -> Option.is_some stay.out
      | None, Some (vehicle, _) -> (
          match find t vehicle with
          | Some vehicle -> Option.is_some vehicle.bound
          | None -> false)
      | None, None ->
          Walk.moving body.man.walk
          || (not (List.is_empty body.legs))
          || Option.is_some body.climbs
          || (Option.is_some body.cover && Option.is_some body.bound)
          || List.exists
               (fun at -> distance at (place body) <= 2. *. wide)
               (Option.to_list water @ places))

let go t numbers ~run ?water places =
  let t = sent t numbers ~run ~water places in
  List.fold_left
    (fun t n ->
      match find t n with
      | Some body when is_ours body && acts body ->
          answer t n ~run
            (if obeys t n ~water places then Voice.Goes else Refuses)
      | Some _ | None -> t)
    t numbers

(* {2 Up a wall, and down} *)

let between (a : Place.t) (b : Place.t) part =
  let at a b = a +. ((b -. a) *. part) in
  { Place.x = at a.x b.x; y = at a.y b.y; z = at a.z b.z }

(* Where one is so many ticks after he began, or [None] once he is done. Up, he
   is slow until his head is 15 over the edge; down, he backs over it first. *)
let climbed { foot; top; up; gone } =
  let high = top.z -. foot.z in
  let at height = Some { foot with z = foot.z +. height } in
  if up then
    let slow = Float.max 0. (high -. 25.) in
    let slowly = slow /. 2. in
    let quickly = (high -. slow) /. 4. in
    if gone < slowly then at (2. *. gone)
    else if gone < slowly +. quickly then at (slow +. (4. *. (gone -. slowly)))
    else
      let over = (gone -. slowly -. quickly) /. 5. in
      if over < 1. then Some (between { foot with z = top.z } top over)
      else None
  else
    let back = distance foot top in
    let down = gone -. back in
    let first = Float.min 15. high in
    if down < 0. then Some (between top { foot with z = top.z } (gone /. back))
    else if down < first /. 4. then at (high -. (4. *. down))
    else
      let left = high -. first -. (3. *. (down -. (first /. 4.))) in
      if left > 0. then at left else None

let climb_on t n body =
  match (body.climbs, body.legs) with
  | Some climb, _ -> (
      let angle = facing climb.foot climb.top in
      let gone = climb.gone +. 1. in
      let stand at body =
        { body with man = { body.man with walk = Walk.standing at ~angle } }
      in
      match climbed { climb with gone } with
      | Some at ->
          change t n (fun body ->
              { (stand at body) with climbs = Some { climb with gone } })
      | None ->
          change t n (fun body ->
              let at = if climb.up then climb.top else climb.foot in
              { (stand at body) with climbs = None; doing = None }))
  | None, _ :: _ when Walk.moving body.man.walk -> t
  | None, On_foot way :: legs ->
      change t n (fun body ->
          let stops =
            List.map (fun at -> { Walk.at; wait = 0.; angle = None }) way
          in
          let man = Order.stand_up body.man in
          let walk =
            Walk.along stops Stay ~speed:2.5 ~from:(place body)
              ~angle:(Walk.angle body.man.walk)
          in
          { body with legs; man = { man with walk; gait = Walking } })
  | None, Climb { foot; top; up } :: legs ->
      change (cue t "ESCALA" foot) n (fun body ->
          {
            body with
            legs;
            climbs = Some { foot; top; up; gone = 0. };
            doing =
              Some
                {
                  name = "ESCALAR_CICLICO";
                  since = 0.;
                  lasts = Float.infinity;
                  again = true;
                };
          })
  | None, [] -> t

let off_by angle = angle -. (360. *. Float.round (angle /. 360.))

(* Its two sides are rowed apart, neither faster than 5. *)
let row ~from ~ahead ~speed bound =
  let far = distance from bound in
  let off = off_by (facing from bound -. ahead) in
  let back = Float.abs off > 135. && far < 120. in
  let off = if back then off_by (off +. 180.) else off in
  let more = 30. *. Float.abs off *. Float.pi /. 180. in
  let part = Float.min 1. (5. /. (speed +. more)) in
  let on = if back then -.speed *. part else speed *. part in
  (towards from ~angle:ahead ~far:on, ahead +. (off *. part), Float.abs off)

(* A degree a tick for each unit of its speed, and 10 at most: asked for more it
   goes the slower. That this is in proportion to the angle is a guess. *)
let drive (vehicle : Mission.vehicle) ~reverses ~from ~ahead ~speed bound =
  let far = distance from bound in
  let off = off_by (facing from bound -. ahead) in
  let back = Float.abs off > reverses && far > girth vehicle /. 2. in
  let off = if back then off_by (off +. 180.) else off in
  let most = Float.min 10. speed in
  let turn = Float.max (-.most) (Float.min most off) in
  let part = Float.min 1. (most /. Float.max 0.01 (Float.abs off)) in
  let on = if back then -.speed *. part else speed *. part in
  let angle = ahead +. turn in
  (towards from ~angle ~far:on, angle, 0.)

(* Its corners and the middles of its sides. *)
let edges (vehicle : Mission.vehicle) ~angle at =
  match vehicle.outline with
  | Round _ -> [ at ]
  | Box { ahead; behind; aside } ->
      List.concat_map
        (fun far ->
          let at = towards at ~angle ~far in
          List.map
            (fun far -> towards at ~angle:(angle +. 90.) ~far)
            [ -.aside; aside ])
        [ ahead; 0.; -.behind ]

(* Where it is then, if it fits there. It climbs steps of three tenths of its
   height, and goes down steps of half of it. *)
let fits t (vehicle : Mission.vehicle) ~angle (at : Place.t) =
  match vehicle.drive with
  | Rowed -> if Ground.afloat t.ground at then Some at else None
  | Driven _ ->
      let lands from (at : Place.t) =
        match Ground.stands t.ground { at with z = from } ~step:20.5 with
        | Some there
          when there.z -. from <= 12.3 && not (Ground.afloat t.ground there) ->
            Some there
        | Some _ | None -> None
      in
      Option.bind (lands at.z at) (fun (at : Place.t) ->
          if
            List.for_all
              (fun edge -> Option.is_some (lands at.z edge))
              (edges vehicle ~angle at)
          then Some at
          else None)

(* Who stands in its way, there. *)
let in_the_way t n (vehicle : Mission.vehicle) ~angle at =
  List.filter_map
    (fun (other, (body : body)) ->
      let solid =
        match body.man.role with
        | Mission.Commando | Soldier _ | Barrel -> acts body
        | Vehicle _ -> other <> n
        | Station _ | House _ | Decoy | Scenery -> false
      in
      if
        solid && outside body && Option.is_none body.rides
        && Float.abs ((place body).z -. (at : Place.t).z) < 40.
        && off_side vehicle ~at ~angle (place body) < width body ~from:at
      then Some (other, body)
      else None)
    (People.bindings t.bodies)

(* Run over, at more than the half of its two speeds; else they stop it. *)
let run_over t (vehicle : Mission.vehicle) ~speed others =
  match vehicle.crushes with
  | Some damage when speed >= (vehicle.speed +. vehicle.fast) /. 2. ->
      let soft, hard =
        List.partition
          (fun (_, (body : body)) ->
            match body.man.role with
            | Commando | Soldier _ -> true
            | Barrel | Vehicle _ | Station _ | House _ | Decoy | Scenery ->
                false)
          others
      in
      ( List.fold_left (fun t (other, _) -> hit t other ~damage Crushed) t soft,
        List.is_empty hard )
  | Some _ | None -> (t, List.is_empty others)

(* How long the sound of its engine is. *)
let engine = 30

let travel t n (body : body) =
  match (body.man.role, body.bound) with
  | Mission.Vehicle vehicle, Some bound when Option.is_some (driver t n vehicle)
    -> (
      let speed = if body.hurries then vehicle.fast else vehicle.speed in
      let from = place body in
      let far = distance from bound in
      if far *. far < (speed *. speed) +. 64. then
        change t n (fun body -> { body with bound = None })
      else
        let ahead = Walk.angle body.man.walk in
        let next, angle, to_turn =
          match vehicle.drive with
          | Rowed -> row ~from ~ahead ~speed bound
          | Driven { reverses } ->
              drive vehicle ~reverses ~from ~ahead ~speed bound
        in
        let t =
          match vehicle.drive with
          | Driven _ when t.clock mod engine = 0 -> cue t "CAMION" from
          | Driven _ | Rowed -> t
        in
        (* What it stands against already does not hold it there. *)
        let held = in_the_way t n vehicle ~angle:ahead from in
        let t, free =
          run_over t vehicle ~speed
            (List.filter
               (fun (other, _) ->
                 not (List.exists (fun (was, _) -> Int.equal was other) held))
               (in_the_way t n vehicle ~angle next))
        in
        match (free, fits t vehicle ~angle next) with
        | true, Some next ->
            change t n (fun body ->
                let walk = Walk.standing next ~angle in
                { body with man = { body.man with walk }; stuck = 0 })
        | true, None | false, (Some _ | None) ->
            change t n (fun body ->
                let stuck = body.stuck + 1 in
                let angle =
                  match vehicle.drive with Rowed -> angle | Driven _ -> ahead
                in
                {
                  body with
                  man = { body.man with walk = Walk.standing from ~angle };
                  stuck;
                  (* A boat turns on the spot for as long as it has to. *)
                  bound =
                    (if stuck >= 3 && to_turn < 30. then None else Some bound);
                }))
  | Vehicle _, Some _ -> change t n (fun body -> { body with bound = None })
  | ( ( Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Scenery ),
      _ ) ->
      t

(* Whoever is in it goes where it goes. *)
let carry_along t n body =
  match vehicle_of t body with
  | None -> t
  | Some (_, its, _, seat) ->
      change t n (fun body ->
          { body with man = { body.man with walk = seated its seat } })

let on_ours t n f =
  match ours t n with Some _ -> say (change t n f) n Voice.Does | None -> t

let lie_down t n =
  on_ours t n (fun body ->
      if Option.is_some body.carries then body
      else { body with man = Order.lie_down body.man })

let stand_up t n =
  on_ours t n (fun body -> { body with man = Order.stand_up body.man })

let decoy = "IT_SEGNUELO"
let decoy_off = "IT_ACTSENUELOOFF"
let decoy_on = "IT_ACTSENUELOON"
let camouflage = "IT_CAMUFLARSE"
let diving_gear = "IT_TRAJEBUZO"
let dinghy = "IT_BALSA"
let photograph = "IT_CARA"
let first_aid = "IT_BOTIQUIN"
let has (body : body) thing = List.exists (String.equal thing) body.things

let swap_things (body : body) ~out ~into =
  let kept =
    List.filter (fun thing -> not (String.equal thing out)) body.things
  in
  { body with things = into @ kept }

(* Down beside him, and its switch in his hand. *)
let leave_decoy t n body =
  match beside t body with
  | None -> refuse t n
  | Some at ->
      let number =
        match People.max_binding_opt t.bodies with
        | Some (last, _) -> last + 1
        | None -> 0
      in
      let man =
        {
          Mission.name = "SEGNUELO";
          animation = "SEGNUELO";
          role = Decoy;
          gait = Walking;
          run = 0.;
          walk = Walk.standing at ~angle:0.;
          watch = None;
          holds = [];
        }
      in
      change
        { t with bodies = People.add number (body_of man) t.bodies }
        n
        (fun body -> swap_things body ~out:decoy ~into:[ decoy_off ])

let turn_decoy t n ~on =
  let turned body = if is_decoy body then { body with sounds = on } else body in
  let out, into = if on then (decoy_off, decoy_on) else (decoy_on, decoy_off) in
  change
    { t with bodies = People.map turned t.bodies }
    n
    (fun body -> swap_things body ~out ~into:[ into ])

let hide t n under =
  let name, lasts, again =
    match under with
    | `Snow -> ("CAMUFLARSE", Float.infinity, false)
    | `Water -> ("BUCEAR", Float.infinity, true)
  in
  change t n (fun body ->
      let body = still body in
      {
        body with
        errand = None;
        held = None;
        legs = [];
        bound = None;
        man = Order.stand_up body.man;
        cover = Some { under; since = 0; hidden = false };
        doing = Some { name; since = 0.; lasts; again };
      })

(* Water all round him, not only under his feet. *)
let in_water t body =
  let from = place body in
  List.for_all (Ground.afloat t.ground)
    (from
    :: List.map
         (fun angle -> towards from ~angle ~far:wide)
         [ 0.; 90.; 180.; 270. ])

let come_out t n body =
  match body.cover with
  | None -> t
  | Some { under = `Water; _ }
    when Option.is_none (Ground.stands t.ground (place body) ~step:35.) ->
      refuse t n
  | Some { under = `Water | `Snow; _ } ->
      change t n (fun body ->
          { body with cover = None; doing = None; bound = None; errand = None })

(* Into the water before him, or as near to that as there is room. *)
let launch t n (body : body) =
  let packed =
    People.fold
      (fun number (its : body) found ->
        match (its.packed_by, its.man.role) with
        | Some by, Vehicle vehicle when Int.equal by n -> Some (number, vehicle)
        | (Some _ | None), _ -> found)
      t.bodies None
  in
  let from = place body in
  let fits vehicle angle =
    let reach = girth vehicle in
    let at = towards from ~angle ~far:(reach +. wide +. 1.) in
    let afloat angle = Ground.afloat t.ground (towards at ~angle ~far:reach) in
    if
      Ground.afloat t.ground at
      && List.for_all afloat [ 0.; 60.; 120.; 180.; 240.; 300. ]
      && Ground.clear t.ground ~from at
    then Some (at, angle)
    else None
  in
  let ahead = Walk.angle body.man.walk in
  let ways =
    List.concat_map
      (fun n ->
        let turn = 11.25 *. float_of_int n in
        [ ahead +. turn; ahead -. turn ])
      (List.init 17 Fun.id)
  in
  let found =
    if Ground.afloat t.ground from && Option.is_none body.rides then
      Option.bind packed (fun (number, vehicle) ->
          Option.map
            (fun (at, angle) -> (number, at, angle))
            (List.find_map (fits vehicle) ways))
    else None
  in
  match found with
  | None -> refuse t n
  | Some (number, at, angle) ->
      let t =
        change t number (fun its ->
            play "INFLAR" 20.
              {
                its with
                man = { its.man with walk = Walk.standing at ~angle };
                carried = false;
                packed_by = None;
                dead = false;
                burns = None;
                life = its.full;
              })
      in
      say
        (change t n (fun body ->
             let body =
               standing (swap_things body ~out:dinghy ~into:[]) ~angle
             in
             play "LANZABARCA" 9. { body with held = None }))
        n Voice.Does

(* What is used as soon as it is taken, where he has it: [None], it is held. *)
let at_once t n (body : body) thing =
  let is it = String.equal thing it && has body it in
  let does t = Some (say t n Voice.Does) in
  if String.equal thing photograph then
    match (body.indoors, get_out t n ~towards:[]) with
    | Some _, _ -> does (order_out t [ n ] ~run:false [])
    | None, Some t -> does t
    | None, None -> Some (refuse t n)
  else if is decoy then does (leave_decoy t n body)
  else if is decoy_off then does (turn_decoy t n ~on:true)
  else if is decoy_on then does (turn_decoy t n ~on:false)
  else if is camouflage then
    Some
      (if Ground.snow t.ground (place body) && Option.is_none body.rides then
         say (hide t n `Snow) n Voice.Does
       else refuse t n)
  else if is dinghy then Some (launch t n body)
  else if is diving_gear then
    Some
      (if in_water t body && Option.is_none (shelter t body) then
         let t = change t n (fun body -> { body with rides = None }) in
         say (hide t n `Water) n Voice.Does
       else refuse t n)
  else None

let in_hand t n tool =
  match ours t n with
  | None -> t
  | Some _ ->
      let t = drop t n in
      change t n (fun body ->
          let body = { body with held = tool; errand = None } in
          match Option.bind tool gun with
          | Some { draw; _ } ->
              play draw (float_of_int drawing)
                { body with rest = Int.max drawing body.rest }
          | None -> body)

let take t n tool =
  match (find t n, tool) with
  | Some ({ cover = Some { under; _ }; dead = false; _ } as body), _ -> (
      match (under, tool) with
      | _, None -> come_out t n body
      | `Water, Some thing when String.equal thing diving_gear ->
          come_out t n body
      | (`Water | `Snow), Some _ -> t)
  | _, None -> in_hand t n None
  | _, Some thing -> (
      match ours t n with
      | None -> t
      | Some body -> (
          match at_once t n body thing with
          | Some t -> t
          | None -> say (in_hand t n tool) n Voice.Does))

let in_reach t body (gun : gun) target =
  let from = place body and at = place target in
  distance from at <= gun.range && Ground.clear t.ground ~from at

let aims t n ~at =
  match (ours t n, find t at) with
  | Some body, Some target ->
      Option.map
        (fun gun ->
          if there target && (not target.dead) && in_reach t body gun target
          then `Yes
          else `No)
        (Option.bind body.held gun)
  | _, _ -> None

(* Five bullets, to both sides of him and at him: what stands where one comes
   down is hit, but none of the player's men. *)
let spray t body target =
  let from = place body and at = place target in
  let far = distance from at and ahead = facing from at in
  List.fold_left
    (fun t side ->
      let lands = towards from ~angle:(ahead +. side) ~far in
      People.fold
        (fun n other t ->
          if
            there other && (not other.dead)
            && (not (is_ours other))
            && distance lands (place other) <= wide
            && Ground.clear t.ground ~from (place other)
          then hit t n ~damage:100 Bullet
          else t)
        t.bodies t)
    t [ -10.; -5.; 0.; 5.; 10. ]

let shoot t n body tool (gun : gun) target_number target =
  if body.rest > 0 || not (in_reach t body gun target) then refuse t n
  else if String.equal tool machine_gun && body.rounds < 5 then refuse t n
  else
    let from = place body in
    let t =
      change t n (fun body ->
          let body = standing body ~angle:(facing from (place target)) in
          let body = play gun.shot 4. body in
          {
            body with
            rest = gun.after;
            errand = None;
            rounds =
              (if String.equal tool machine_gun then body.rounds - 5
               else body.rounds);
          })
    in
    if String.equal tool machine_gun then
      spray (noise (cue t "METRALL0" from) ~by:n from 400.) body target
    else if String.equal tool harpoon then
      hit t target_number ~damage:100 Harpoon
    else
      hit
        (noise (cue t "PISTOLA" from) ~by:n from 600.)
        target_number ~damage:40 Bullet

let is_dinghy body =
  match body.man.role with
  | Mission.Vehicle { drive = Rowed; explodes = None; _ } -> true
  | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
  | Scenery ->
      false

let can_fold t n (body : body) target =
  let in_it =
    People.exists
      (fun _ (other : body) ->
        Option.fold other.rides ~none:false ~some:(fun (its, _) ->
            Int.equal its target)
        && acts other)
      t.bodies
  in
  match find t target with
  | Some its ->
      String.equal body.man.name "LANCHERO"
      && is_dinghy its && there its && (not in_it)
      && Option.fold its.folds ~none:true ~some:(fun (_, by) -> by = n)
  | None -> false

let can_lift body target =
  String.equal body.man.name "COMANDO"
  && Option.is_none body.carries
  && there target
  && (is_barrel target || is_decoy target || (target.dead && is_soldier target))

let wounded body = is_ours body && acts body && body.life < body.full

let heal t n ~whom =
  let t =
    change t whom (fun body ->
        { body with life = Int.min body.full (body.life + 34) })
  in
  change t n (fun body ->
      let body = { body with uses = body.uses - 1 } in
      if body.uses > 0 then body
      else { (swap_things body ~out:first_aid ~into:[]) with held = None })

let enter t n ~house ~run =
  match (ours t n, find t house) with
  | ( Some { rides = None; carries = None; _ },
      Some ({ man = { role = House { hides = true; _ }; _ }; _ } as its) )
    when there its ->
      answer
        (change t n (fun body ->
             {
               body with
               legs = [];
               errand = Some (Enter, house, run);
               bound = None;
             }))
        n ~run Voice.Does
  | Some { rides = None; carries = Some _; _ }, Some _ -> refuse t n
  | _, _ -> t

let use t n ~on ~run =
  match (ours t n, find t on) with
  | Some ({ held = Some tool; _ } as body), Some target when not (busy body)
    -> (
      let sent errand =
        answer
          (change t n (fun body ->
               { body with legs = []; errand = Some (errand, on, run) }))
          n ~run Voice.Does
      in
      match gun tool with
      | None when String.equal tool first_aid ->
          if not (wounded target) then t
          else if Int.equal on n then heal t n ~whom:on
          else sent Heal
      | Some gun -> if target.dead then t else shoot t n body tool gun on target
      | None ->
          if String.equal tool knife && is_soldier target && acts target then
            sent Stab
          else if
            String.equal tool hand
            && (can_lift body target || can_fold t n body on)
          then
            (* He never runs to a barrel. *)
            answer
              (change t n (fun body ->
                   {
                     body with
                     legs = [];
                     errand = Some (Lift, on, run && not (is_barrel target));
                   }))
              n ~run Voice.Does
          else t)
  | _, _ -> t

let embark t n ~vehicle ~run =
  match (ours t n, find t vehicle) with
  | None, Some ({ man = { role = Vehicle _; _ }; _ } as its) when dives t n ->
      change t n (fun body ->
          {
            body with
            errand = Some (Board, vehicle, false);
            bound = Some (place its);
          })
  | Some { rides = None; _ }, Some { man = { role = Vehicle _; _ }; _ } ->
      answer
        (change t n (fun body ->
             {
               body with
               legs = [];
               errand = Some (Board, vehicle, run);
               bound = None;
             }))
        n ~run Voice.Does
  | _, _ -> t

(* A tick on the way to whom he is sent to, and what he does there. *)
let on_errand t n body =
  match body.errand with
  | None -> t
  | Some (errand, whom, run) -> (
      match find t whom with
      | None -> change t n (fun body -> { body with errand = None })
      | Some target -> (
          let from = place body and at = place target in
          let wanted =
            match errand with
            | Stab -> acts target
            | Lift -> can_lift body target || can_fold t n body whom
            | Heal -> wounded target
            | Board -> there target && acts target
            | Enter -> there target
          in
          let reached =
            match (errand, target.man.role) with
            | (Board | Lift), Vehicle vehicle ->
                let angle = Walk.angle target.man.walk in
                off_side vehicle ~at ~angle from <= wide +. 2.
            | Enter, _ -> distance from at <= touching
            | (Stab | Lift | Board | Heal), _ ->
                distance from at <= touching && Float.abs (from.z -. at.z) < 1.
          in
          (* He can't walk to the middle of one, nor on water. *)
          let nearest (a : Place.t) b =
            Float.compare (distance from a) (distance from b)
          in
          let goals =
            match target.man.role with
            | House _ -> List.sort nearest (doorsteps t target)
            | Vehicle vehicle ->
                let its = Walk.angle target.man.walk in
                List.sort nearest
                  (List.filter_map
                     (fun n ->
                       let angle = 15. *. float_of_int n in
                       Ground.stands t.ground ~step:35.
                         (at_side vehicle ~at ~angle:its ~towards:angle))
                     (List.init 24 Fun.id))
            | Commando | Soldier _ | Barrel | Station _ | Decoy | Scenery ->
                [ at ]
          in
          let stopped body =
            let body = standing body ~angle:(facing from at) in
            { body with errand = None; man = Order.stand_up body.man }
          in
          match (wanted, errand) with
          | false, (Stab | Lift | Board | Heal | Enter) ->
              change t n (fun body -> { (still body) with errand = None })
          (* He waits there until the door is open. *)
          | true, Enter when reached ->
              if Walk.moving body.man.walk then
                change t n (standing ~angle:(facing from at))
              else t
          | true, Board when reached -> board t n ~vehicle:whom
          | true, Stab when reached ->
              change (cue t "CUCHI" from) n (fun body ->
                  {
                    (play "SACACUCHILLO" 13. (stopped body)) with
                    blow = Some (6, whom);
                  })
          | true, Heal when reached -> heal (change t n stopped) n ~whom
          | true, Lift when reached && is_dinghy target ->
              if Option.is_some target.folds then t
              else
                let t =
                  change t n (fun body ->
                      play "LANZABARCA" 9. { (stopped body) with held = None })
                in
                change t whom (fun its ->
                    { (play "INFLAR2" 20. its) with folds = Some (20, n) })
          | true, Lift when reached && is_decoy target ->
              let t =
                change t n (fun body ->
                    let body = { (stopped body) with held = None } in
                    let body = swap_things body ~out:decoy_on ~into:[] in
                    swap_things body ~out:decoy_off ~into:[ decoy ])
              in
              change t whom (fun body ->
                  { body with gone = true; sounds = false })
          | true, Lift when reached ->
              let t =
                change t n (fun body ->
                    let body = stopped body in
                    let body = { body with carries = Some whom } in
                    if is_barrel target then play "COGEBARRIL" 3. body else body)
              in
              change t whom (fun body -> { body with carried = true })
          | true, (Stab | Lift | Board | Heal | Enter) ->
              (* The way again, whenever he has gone from where it ends. *)
              let stale =
                match body.bound with
                | Some bound ->
                    distance bound at > wide || not (Walk.moving body.man.walk)
                | None -> true
              in
              if not stale then t
              else
                let man = Order.go t.ground ~run goals body.man in
                if Walk.moving man.walk then
                  change t n (fun body -> { body with man; bound = Some at })
                else change t n (fun body -> { body with errand = None })))

(* How fast one dives is not known: as he crawls. *)
let diving = 2.5

let dive_on t n body =
  match (body.cover, body.bound) with
  | Some { under = `Water; _ }, Some bound -> (
      let from = place body in
      let boat =
        match body.errand with
        | Some (Board, number, _) ->
            Option.bind (find t number) (fun boat ->
                match boat.man.role with
                | Vehicle vehicle
                  when off_side vehicle ~at:(place boat)
                         ~angle:(Walk.angle boat.man.walk) from
                       <= wide +. 2. ->
                    Some number
                | Vehicle _ | Commando | Soldier _ | Barrel | Station _
                | House _ | Decoy | Scenery ->
                    None)
        | Some ((Stab | Lift | Heal | Enter), _, _) | None -> None
      in
      match boat with
      | Some boat ->
          board
            (change t n (fun body ->
                 { body with cover = None; doing = None; bound = None }))
            n ~vehicle:boat
      | None ->
          let angle = facing from bound in
          let far = Float.min diving (distance from bound) in
          let next = towards from ~angle ~far in
          if far < 0.5 || not (Ground.afloat t.ground next) then
            change t n (fun body -> { body with bound = None })
          else
            change t n (fun body ->
                let walk = Walk.standing next ~angle in
                { body with man = { body.man with walk } }))
  | (Some _ | None), _ -> t

(* Hidden once he has had the time, and as soon as nobody sees him. *)
let hide_on sights t n body =
  match body.cover with
  | None -> t
  | Some ({ under; since; hidden } as cover) ->
      let needs = match under with `Snow -> 60 | `Water -> 40 in
      let seen =
        People.exists
          (fun _ men ->
            List.exists (fun (man : Mind.seen) -> Int.equal man.who n) men)
          sights
      in
      let since = since + 1 in
      change t n (fun body ->
          {
            body with
            cover =
              Some
                {
                  cover with
                  since;
                  hidden = hidden || (since >= needs && not seen);
                };
          })

(* {1 Soldiers} *)

let gone_to t body speed at ~gait =
  let close =
    match body.bound with
    | Some bound -> distance bound at < wide
    | None -> false
  in
  if close && Walk.moving body.man.walk then body
  else
    let from = place body in
    let angle = Walk.angle body.man.walk in
    match Ground.way t.ground ~from at with
    | None -> { (still body) with bound = Some at; blocked = true }
    | Some way ->
        let stops =
          List.map (fun at -> { Walk.at; wait = 0.; angle = None }) way
        in
        let walk = Walk.along stops Stay ~speed ~from ~angle in
        {
          body with
          man = { body.man with walk; gait };
          bound = Some at;
          blocked = false;
        }

let leave_round body =
  if Option.is_some body.round then body
  else { body with round = Some body.man.walk }

let shouted t n at (shout : Mind.shout) =
  let cry sound radius = noise (cue t sound at) ~by:n at radius in
  match shout with
  | Halt -> cry "ALTO" 80.
  | Who_goes_there -> cry "QUIENVA" 150.
  | Body_found -> cry "VOZALARM" 150.
  | Alarm -> cry "VOZALARM" 300.

let machine_gun_burst aim = { aim; shots = 8; left = 8; arc = 10.; every = 2 }

(* A nest's gun does not sweep: it shoots at where he will be when half the
   burst is gone. *)
let nest_burst body ~(at : Place.t) =
  let ahead = 7. in
  let on was is = is +. (ahead *. (is -. was)) in
  let aim = { at with x = on body.before.x at.x; y = on body.before.y at.y } in
  { aim; shots = 10; left = 10; arc = 0.; every = 1 }

let fire t n ~at:target =
  match (find t n, find t target) with
  | Some ({ man = { role = Soldier { weapon; _ }; _ }; _ } as body), Some aimed
    -> (
      let from = place body and at = place aimed in
      let t = change t n (play "DISPARAR" 6.) in
      let t = change t target (fun body -> { body with wanted = true }) in
      let single sound radius =
        let t = noise (cue t sound from) ~by:n from radius in
        if Ground.clear t.ground ~from at then hit t target ~damage:30 Bullet
        else t
      in
      match weapon with
      | Rifle -> single "FUSIL" 400.
      | Pistol -> single "PISTOLA" 600.
      | Machine_gun ->
          let t = noise (cue t "METRALL0" from) ~by:n from 400. in
          change t n (fun body ->
              { body with burst = Some (machine_gun_burst at) })
      | Nest ->
          let t = noise (cue t "AMETRALL" from) ~by:n from 500. in
          change t n (fun body ->
              { body with burst = Some (nest_burst aimed ~at) }))
  | _, _ -> t

(* One of the player's men is in it. *)
let taken t vehicle =
  List.exists (fun (n, _) -> Option.is_some (ours t n)) (riders t vehicle)

(* One bullet of a burst, which goes across his aim from one side to the other.
   Each is as wide as 5 to each side, and lands up to 5 off, each way. *)
let burst t n body ({ aim; shots; left; arc; every = _ } as rest) =
  let from = place body in
  let side =
    arc -. (2. *. arc *. float_of_int (left - 1) /. float_of_int (shots - 1))
  in
  let off way = float_of_int ((Hashtbl.hash (n, t.clock, way) mod 11) - 5) in
  let lands =
    let at =
      towards from ~angle:(facing from aim +. side) ~far:(distance from aim)
    in
    { at with x = at.x +. off `X; y = at.y +. off `Y }
  in
  let t =
    change t n (fun body ->
        {
          body with
          burst =
            (if left > 1 then Some { rest with left = left - 1 } else None);
        })
  in
  People.fold
    (fun other body t ->
      if
        outside body && acts body
        && (is_ours body || is_barrel body || taken t other)
        && Option.is_none (shelter t body)
        && distance lands (place body) <= width body ~from:lands +. 5.
        && Ground.clear t.ground ~from (place body)
      then hit t other ~damage:30 Bullet
      else t)
    t.bodies t

let act n t (act : Mind.act) =
  match (act, find t n) with
  | _, None -> t
  | Stop, Some _ ->
      change t n (fun body ->
          let body = leave_round body in
          {
            (still body) with
            bound = None;
            man = { (still body).man with gait = Walking };
          })
  | Face angle, Some _ ->
      change t n (fun body -> standing (leave_round body) ~angle)
  | Run_to at, Some _ ->
      change t n (fun body -> gone_to t (leave_round body) 3. at ~gait:Running)
  | Walk_to at, Some _ ->
      change t n (fun body -> gone_to t (leave_round body) 2.5 at ~gait:Walking)
  | Resume, Some { round = Some round; _ } ->
      change t n (fun body ->
          gone_to t { body with bound = None } 1.5 (Walk.at round) ~gait:Walking)
  | Resume, Some { round = None; _ } -> t
  | Shout shout, Some body -> shouted t n (place body) shout
  | Fire_at target, Some _ -> fire t n ~at:target

let patrol body =
  match body.man.role with
  | Mission.Soldier { patrol; _ } -> patrol
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
      None

let mates body other =
  match (patrol body, patrol other) with
  | Some one, Some another -> String.equal one another
  | _, _ -> false

let hidden body =
  match body.cover with Some { hidden; _ } -> hidden | None -> false

let seen_by t body =
  match body.man.watch with
  | None -> []
  | Some watch ->
      let at = place body and facing = Walk.angle body.man.walk in
      List.filter_map
        (fun (n, other) ->
          if
            is_ours other && acts other && outside other
            && (not (hidden other))
            && Watch.sees t.ground watch ~at ~body:facing
                 { at = place other; lying = lying other }
          then
            Some
              {
                Mind.who = n;
                at = place other;
                moved = distance other.before (place other);
                wanted = other.wanted || Option.is_some other.rides;
              }
          else None)
        (People.bindings t.bodies)

let dead_seen t body mind =
  match (body.man.watch, Mind.calm mind) with
  | Some watch, true ->
      let at = place body and facing = Walk.angle body.man.walk in
      People.fold
        (fun _ other found ->
          match found with
          | Some _ -> found
          | None ->
              if
                is_soldier other && other.dead && there other
                && Watch.sees t.ground watch ~at ~body:facing
                     { at = place other; lying = true }
              then Some (place other)
              else None)
        t.bodies None
  | Some _, false | None, _ -> None

(* The newest one he sees, where it is newer than all he has seen of that man. *)
let track_seen t body =
  match body.man.watch with
  | None -> None
  | Some watch ->
      let at = place body and facing = Walk.angle body.man.walk in
      List.find_opt
        (fun track ->
          let seen =
            Option.value ~default:(-1)
              (List.find_map
                 (fun (whose, left_at) ->
                   if Int.equal whose track.whose then Some left_at else None)
                 body.noticed)
          in
          track.left_at > seen
          && Watch.sees t.ground watch ~at ~body:facing
               { at = track.spot; lying = true })
        t.tracks

let heard noises n at =
  let reaches noise =
    noise.by <> n && distance noise.place at <= noise.radius
  in
  let nearest a b = Float.compare (distance a.place at) (distance b.place at) in
  match List.sort nearest (List.filter reaches noises) with
  | noise :: _ -> Some noise
  | [] -> None

(* What one of a patrol sees, its others know. *)
let shared sights t body own =
  match patrol body with
  | None -> own
  | Some _ ->
      let known = List.map (fun (seen : Mind.seen) -> seen.who) own in
      let others =
        People.fold
          (fun n other all ->
            if mates body other && acts other then
              Option.value (People.find_opt n sights) ~default:[] @ all
            else all)
          t.bodies []
      in
      own
      @ List.sort_uniq
          (fun (a : Mind.seen) (b : Mind.seen) -> Int.compare a.who b.who)
          (List.filter
             (fun (seen : Mind.seen) ->
               not (List.exists (Int.equal seen.who) known))
             others)

let all_calm t body =
  People.for_all
    (fun _ other ->
      (not (mates body other))
      || (not (acts other))
      || Option.fold other.mind ~none:true ~some:Mind.calm)
    t.bodies

(* Where he waits for the door of the house he saw one go into. *)
let at_door t body house =
  match find t house with
  | Some its -> there its && distance (place body) (place its) <= 30.
  | None -> false

let think noises sights t n =
  let own = Option.value (People.find_opt n sights) ~default:[] in
  match find t n with
  | Some { indoors = Some _; _ } -> t
  | Some { follows = Some house; hurt = false; _ } as found
    when List.is_empty own
         && Option.fold found ~none:false ~some:(fun body ->
             at_door t body house) ->
      change t n (fun body ->
          if Walk.moving body.man.walk then still body else body)
  | Some ({ mind = Some mind; _ } as body) when acts body ->
      let seen = shared sights t body own in
      let at = place body in
      let heard = heard noises n at in
      let track = track_seen t body in
      let senses =
        {
          Mind.at;
          seen;
          heard = Option.map (fun noise -> noise.place) heard;
          decoy = Option.fold heard ~none:false ~some:(fun noise -> noise.decoy);
          body = dead_seen t body mind;
          print = Option.map (fun track -> (track.spot, track.points)) track;
          hurt = body.hurt;
          way =
            (if body.blocked then `Blocked
             else if Walk.moving body.man.walk then `Going
             else `There);
        }
      in
      let random = Hashtbl.hash (n, t.clock) in
      let mind, does = Mind.tick ~random senses mind in
      let looked =
        Option.map
          (fun watch ->
            Watch.look watch
              (match own with
              | (first : Mind.seen) :: _ -> Some first.at
              | [] -> None))
          body.man.watch
      in
      let t =
        change t n (fun body ->
            {
              body with
              mind = Some mind;
              hurt = false;
              noticed =
                (match track with
                | Some { whose; left_at; _ } ->
                    (whose, left_at) :: List.remove_assoc whose body.noticed
                | None -> body.noticed);
              (* Whom he sees draws him more than where one went. *)
              follows =
                (if List.is_empty own && not (Mind.calm mind) then body.follows
                 else None);
              man = { body.man with watch = looked };
            })
      in
      List.fold_left (act n) t does
  | Some _ | None -> t

(* Back on his round, once all of his patrol are. *)
let resume t n body =
  match (body.round, body.mind) with
  | Some round, Some mind when Mind.calm mind && all_calm t body ->
      change t n (fun body ->
          {
            body with
            round = None;
            bound = None;
            blocked = false;
            man = { body.man with walk = round; gait = Walking };
          })
  | _, _ -> t

(* {1 Time} *)

let each f t = People.fold (fun n _ t -> f t n) t.bodies t

(* Those who saw him go in, of the soldiers who leave their rounds. *)
let saw_enter sights t n ~house =
  let saw other =
    List.exists
      (fun (seen : Mind.seen) -> Int.equal seen.who n)
      (Option.value (People.find_opt other sights) ~default:[])
  in
  {
    t with
    bodies =
      People.mapi
        (fun other body ->
          match body.man.role with
          | Mission.Soldier { leaves = true; _ } when acts body && saw other ->
              { body with follows = Some house }
          | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _
          | Decoy | Scenery ->
              body)
        t.bodies;
  }

(* Who is at the door to go in, and who to come out. *)
let at_the_door t house =
  let its (body : body) =
    match (body.indoors, body.errand) with
    | Some { house = where; out = Some out; _ }, _ when Int.equal where house ->
        Some (`Out out)
    | None, Some (Enter, where, _) when Int.equal where house && not (busy body)
      -> (
        match find t house with
        | Some door when distance (place body) (place door) <= touching ->
            Some `In
        | Some _ | None -> None)
    | None, _
      when Option.equal Int.equal body.follows (Some house)
           && at_door t body house ->
        Some `In
    | (Some _ | None), _ -> None
  in
  List.filter_map
    (fun (n, body) ->
      if acts body then Option.map (fun way -> (n, way)) (its body) else None)
    (People.bindings t.bodies)

(* Those who were told to go together do, as each has a spot of his own. *)
let rec let_out t house = function
  | [] -> t
  | (_, first) :: _ as all ->
      let together, others =
        List.partition (fun (_, out) -> Int.equal out.told first.told) all
      in
      let numbers = List.map fst together in
      let t =
        List.fold_left
          (fun t n -> come_outside t n house ~places:first.places)
          t numbers
      in
      let t =
        if List.is_empty first.places then t
        else walk t numbers ~run:first.run first.places
      in
      let_out t house others

(* It opens while somebody is at it, and once it is open they go through. It
   stays so for 5 ticks after the last of them. *)
let open_and_shut sights t number =
  match find t number with
  | Some ({ man = { role = House _; _ }; _ } as house) when there house -> (
      match at_the_door t number with
      | [] when house.unused >= 5 ->
          change t number (fun body ->
              { body with door = Int.max 0 (body.door - 1) })
      | [] ->
          change t number (fun body -> { body with unused = body.unused + 1 })
      | _ :: _ when house.door < door_open ->
          change t number (fun body ->
              { body with door = body.door + 1; unused = 0 })
      | waiting ->
          let t = change t number (fun body -> { body with unused = 0 }) in
          let outs =
            List.filter_map
              (fun (n, way) ->
                match way with `Out out -> Some (n, out) | `In -> None)
              waiting
          in
          List.fold_left
            (fun t (n, way) ->
              match way with
              | `Out _ -> t
              | `In ->
                  go_in (saw_enter sights t n ~house:number) n ~house:number)
            (let_out t house outs) waiting)
  | Some _ | None -> t

(* How long a soldier looks for someone in there is not known. *)
let searches_for = 20

(* A soldier in a house shoots the player's men there, and comes out once there
   are none. *)
let indoors_on t _ (body : body) =
  match body.indoors with
  | None -> t
  | Some stay when is_soldier body ->
      let found =
        List.filter (fun (_, other) -> is_ours other) (within t stay.house)
      in
      if List.is_empty found then t
      else if t.clock mod 5 = 0 then
        List.fold_left
          (fun t (n, _) -> hit t n ~indoors:true ~damage:30 Bullet)
          (cue t "FUSIL" (place body))
          found
      else t
  | Some _ -> t

let stay_on t n (body : body) =
  match body.indoors with
  | None -> t
  | Some stay ->
      let alone =
        not
          (List.exists (fun (_, other) -> is_ours other) (within t stay.house))
      in
      let out =
        if is_soldier body && alone && stay.spent >= searches_for then
          Some { places = []; run = false; told = t.clock }
        else stay.out
      in
      change t n (fun body ->
          { body with indoors = Some { stay with spent = stay.spent + 1; out } })

(* Into the knapsack, once it is flat. *)
let fold_up t n (its : body) =
  match its.folds with
  | None -> t
  | Some (left, by) when left > 1 ->
      change t n (fun its -> { its with folds = Some (left - 1, by) })
  | Some (_, by) ->
      change
        (change t n (fun its ->
             { its with folds = None; carried = true; packed_by = Some by }))
        by
        (fun body -> swap_things body ~out:dinghy ~into:[ dinghy ])

let with_acting f t n =
  match find t n with
  | Some body when acts body -> f t n body
  | Some _ | None -> t

let strike t n body =
  match body.blow with
  | None -> t
  | Some (left, whom) when left <= 1 ->
      hit
        (change t n (fun body -> { body with blow = None }))
        whom ~damage:120 Blade
  | Some (left, whom) ->
      change t n (fun body -> { body with blow = Some (left - 1, whom) })

(* Who shoots at someone marks him, until that soldier no longer does. *)
let unmark t =
  let aimed_at =
    People.fold
      (fun _ body all ->
        match Option.bind body.mind Mind.aiming_at with
        | Some target -> target :: all
        | None -> all)
      t.bodies []
  in
  {
    t with
    bodies =
      People.mapi
        (fun n body ->
          if body.wanted && not (List.exists (Int.equal n) aimed_at) then
            { body with wanted = false }
          else body)
        t.bodies;
  }

(* A station's explosion goes on, and then it is no more. *)
let burn t n body =
  match (body.man.role, body.burns) with
  | Mission.Station { lasts; _ }, Some burnt ->
      change t n (fun body -> { body with gone = burnt >= lasts })
  | ( ( Station _ | Commando | Soldier _ | Barrel | Vehicle _ | House _ | Decoy
      | Scenery ),
      _ ) ->
      t

(* A flame a tick for as long as it burns: where, is a guess. *)
let set_alight t n body =
  let flame ~lasts ~wide =
    let t =
      change t n (fun body ->
          { body with burns = Option.map (Int.add 1) body.burns })
    in
    match body.burns with
    | Some burnt when burnt < lasts ->
        let some what most =
          float_of_int (Hashtbl.hash (what, n, t.clock) mod 1000)
          /. 1000. *. most
        in
        let at =
          towards (place body) ~angle:(some `Way 360.) ~far:(some `Far wide)
        in
        { t with flames = { at; since = 0. } :: t.flames }
    | Some _ | None -> t
  in
  match body.man.role with
  | Mission.Station { lasts; _ } when Option.is_some body.burns ->
      flame ~lasts ~wide:70.
  | Vehicle { explodes = Some { burning; _ }; _ } when body.dead ->
      flame ~lasts:burning ~wide:45.
  | Station _ | Vehicle _ | Commando | Soldier _ | Barrel | House _ | Decoy
  | Scenery ->
      t

(* {2 In the snow} *)

let prints_last = 500

(* Not on foot, his are only those of what he drives. *)
let leave_prints t n body =
  let at = place body in
  let far = distance body.trod at in
  let angle = Walk.angle body.man.walk in
  let leave feet =
    let foot (at : Place.t) =
      (* None is quite in line with the last. *)
      let off what =
        float_of_int ((Hashtbl.hash (what, n, t.clock) mod 3) - 1)
      in
      if Ground.snow t.ground at then
        Some
          {
            foot = { at with x = at.x +. off `X; y = at.y +. off `Y };
            way = facing body.trod at;
            age = 0.;
          }
      else None
    in
    let t = { t with prints = List.filter_map foot feet @ t.prints } in
    change t n (fun body -> { body with trod = at })
  in
  match body.man.role with
  | (Mission.Commando | Soldier _)
    when far >= 5. && outside body && Option.is_none body.rides ->
      let t = leave [ at ] in
      let last =
        List.find_opt (fun track -> Int.equal track.whose n) t.tracks
      in
      let is_new =
        match last with
        | None -> true
        | Some { spot; points; _ } ->
            let gone = distance spot at in
            gone >= 80.
            || (gone >= 40. && Float.abs (off_by (angle -. points)) > 10.)
      in
      if is_ours body && is_new && Ground.snow t.ground at then
        let track =
          { whose = n; spot = at; points = angle; left_at = t.clock }
        in
        { t with tracks = track :: t.tracks }
      else t
  | Vehicle ({ drive = Driven _; _ } as vehicle) when far >= 5. ->
      leave (edges vehicle ~angle at)
  | Commando | Soldier _ | Vehicle _ | Barrel | Station _ | House _ | Decoy
  | Scenery ->
      t

(* Once it is over it stays as it ended. *)
let judge t =
  let any is = People.exists (fun _ body -> is body) t.bodies in
  let left name =
    any (fun body -> String.equal body.man.name name && not body.gone)
  in
  let done_ =
    match t.objectives with
    | [] -> false
    | names -> not (List.exists left names)
  in
  match t.outcome with
  | Some _ -> t
  | None when any (fun body -> is_ours body && body.dead) ->
      { t with outcome = Some Lost }
  | None -> if done_ then { t with outcome = Some Won } else t

(* The map changes in the fourth tick of a station's explosion. *)
let ruins t =
  People.fold
    (fun _ body ruins ->
      match (body.man.role, body.burns) with
      | Mission.Station { ruin; _ }, Some burnt when burnt >= 4 -> ruin @ ruins
      | ( ( Station _ | Commando | Soldier _ | Barrel | Vehicle _ | House _
          | Decoy | Scenery ),
          _ ) ->
          ruins)
    t.bodies []

let mans_nest body =
  match body.man.role with
  | Mission.Soldier { weapon = Nest; _ } -> acts body
  | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Scenery ->
      false

(* The gun of a nest, which points where its gunner does. *)
let turn_guns t =
  let gunners =
    List.filter mans_nest (List.map snd (People.bindings t.bodies))
  in
  let turn gun =
    let its gunner = distance (place gunner) (place gun) < 1. in
    match (gun.man.animation, List.find_opt its gunners) with
    | "METRALLA", Some gunner ->
        let gun = standing gun ~angle:(Walk.angle gunner.man.walk) in
        if Option.is_some gunner.burst then
          if Option.is_some gun.doing then gun
          else
            {
              gun with
              doing =
                Some { name = "DISPARA"; since = 0.; lasts = 10.; again = true };
            }
        else { gun with doing = None }
    | _, (Some _ | None) -> gun
  in
  if List.is_empty gunners then t
  else { t with bodies = People.map turn t.bodies }

(* Soldiers hear it in every tick, the player now and then. *)
let sound_on t n body =
  if body.sounds && there body then
    let place = place body in
    let noise = { place; radius = 300.; by = n; decoy = true } in
    let t = { t with noises = noise :: t.noises } in
    if t.clock mod 30 = 0 then cue t "SEGNUELO" place else t
  else t

let tick t =
  let noises = t.noises in
  let t = { t with noises = []; clock = t.clock + 1 } in
  let t =
    each
      (fun t n ->
        match find t n with
        | Some ({ fuse = true; _ } as body) -> explode t n body
        | Some _ | None -> t)
      t
  in
  let t = each (with_acting strike) t in
  let sights =
    People.filter_map
      (fun _ body ->
        if is_soldier body && acts body then Some (seen_by t body) else None)
      t.bodies
  in
  let t = each (think noises sights) t in
  let t = each (with_acting resume) t in
  let t =
    each
      (with_acting (fun t n body ->
           match body.burst with
           | Some left when t.clock mod left.every = 0 -> burst t n body left
           | Some _ | None -> t))
      t
  in
  let t =
    each
      (with_acting (fun t n body ->
           if busy body || Option.is_some body.cover then t
           else on_errand t n body))
      t
  in
  let t = each (open_and_shut sights) t in
  let t =
    each (fun t n -> Option.fold (find t n) ~none:t ~some:(fold_up t n)) t
  in
  let t = each (with_acting indoors_on) t in
  let t = each (with_acting stay_on) t in
  let t = turn_guns t in
  let t = each (with_acting sound_on) t in
  let t = each (with_acting dive_on) t in
  let t = each (with_acting (hide_on sights)) t in
  let t = each (with_acting travel) t in
  let t = each (with_acting climb_on) t in
  let t = each (with_acting carry_along) t in
  let t = each (with_acting leave_prints) t in
  let t =
    each
      (fun t n ->
        Option.fold (find t n) ~none:t ~some:(fun body -> set_alight t n body))
      t
  in
  let t = judge (unmark (each (with_acting burn) t)) in
  {
    t with
    tracks =
      (* Newest first, so the old are all at the end. *)
      (if t.clock mod 20 > 0 then t.tracks
       else
         List.filter
           (fun track -> t.clock - track.left_at < prints_last)
           t.tracks);
    bodies =
      People.map
        (fun body ->
          { body with rest = Int.max 0 (body.rest - 1); before = place body })
        t.bodies;
  }

let pass_for ticks t =
  let on body =
    let doing =
      Option.bind body.doing (fun move ->
          let since = move.since +. ticks in
          if since >= move.lasts then None else Some { move with since })
    in
    let body =
      if acts body && there body && not (busy body) then
        {
          body with
          man = { body.man with walk = Walk.after ticks body.man.walk };
        }
      else body
    in
    { body with doing }
  in
  let blasts =
    List.filter_map
      (fun blast ->
        let since = blast.since +. ticks in
        if since > 40. then None else Some { blast with since })
      t.blasts
  in
  let flames =
    List.filter_map
      (fun (flame : blast) ->
        let since = flame.since +. ticks in
        if since > 20. then None else Some { flame with since })
      t.flames
  in
  let older = ticks /. float_of_int prints_last in
  let prints =
    List.filter_map
      (fun print ->
        let age = print.age +. older in
        if age >= 1. then None else Some { print with age })
      t.prints
  in
  {
    t with
    bodies = People.map on t.bodies;
    blasts;
    flames;
    prints;
    part = t.part +. ticks;
  }

let rec pass ticks t =
  let left = 1. -. t.part in
  if ticks < left then pass_for ticks t
  else pass (ticks -. left) { (tick (pass_for left t)) with part = 0. }

let after ticks t =
  let t = pass ticks t in
  { t with heard = t.cues; cues = []; said = List.rev t.says; says = [] }

let cues t = t.heard
let said t = t.said
let blasts t = t.blasts
let flames t = t.flames
let craters t = t.craters
let prints t = t.prints

let at_hand t (body : body) =
  match (body.indoors, vehicle_of t body) with
  | None, None -> body.things
  | Some _, _ -> [ photograph ]
  | None, Some (_, _, vehicle, _) ->
      (* He can dive from a small boat. *)
      let dives (vehicle : Mission.vehicle) =
        match vehicle.drive with Rowed -> true | Driven _ -> false
      in
      photograph
      :: List.filter
           (fun thing -> dives vehicle && String.equal thing diving_gear)
           body.things

let people t =
  List.filter_map
    (fun (number, body) ->
      if there body then
        Some
          {
            number;
            one = body.man;
            health = float_of_int body.life /. float_of_int body.full;
            alive = not body.dead;
            aims_at = Option.bind body.mind Mind.aiming_at;
            aboard = Option.is_some body.rides;
            covered = Option.is_some (shelter t body);
            indoors = Option.is_some body.indoors;
            things = at_hand t body;
            move = body.doing;
            tool = body.held;
            load =
              Option.map
                (fun load -> load.man.role)
                (Option.bind body.carries (find t));
          }
      else None)
    (People.bindings t.bodies)

let outcome t = t.outcome
