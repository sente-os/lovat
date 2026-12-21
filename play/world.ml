module Place = Formats.Place
module People = State.People

type outcome = State.outcome = Won | Lost
type cue = State.cue = { sound : string; at : Place.t }
type blast = State.blast = { at : Place.t; since : float }
type print = State.print = { foot : Place.t; way : float; age : float }

type move = State.move = {
  name : string;
  since : float;
  lasts : float;
  again : bool;
}

type person = State.person = {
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
type t = State.t

let make = State.make
let ground = State.ground
let go = Commands.go
let take = Commands.take
let use = Commands.use
let enter = Commands.enter
let embark = Commands.embark
let work = Commands.work
let climb = Commands.climb

let on_wall t n =
  match State.find t n with
  | Some body -> Option.is_some body.climbs
  | None -> false

let can_climb t n =
  match State.ours t n with
  | Some ({ rides = None; indoors = None; _ } as body) -> Moves.climber body
  | Some _ | None -> false

let fire = Commands.fire
let has_gun = Commands.has_gun

let can_work (t : State.t) n ~on =
  match (State.ours t n, State.find t on) with
  | Some body, Some its ->
      Option.is_none body.rides && Machines.can_work body its
  | Some _, None | None, _ -> false

let aims = Kit.aims
let collect = Commands.collect
let throws = Kit.throws

let offers (t : State.t) n ~from =
  match (State.ours t n, State.find t from) with
  | Some ({ rides = None; _ } as body), Some target ->
      Commands.can_collect body target
  | Some _, _ | None, _ -> false

let throw = Kit.throw
let lie_down = Kit.lie_down
let stand_up = Kit.stand_up
let each f (t : State.t) = People.fold (fun n _ t -> f t n) t.bodies t

let with_acting f (t : State.t) n =
  match State.find t n with
  | Some body when State.acts body -> f t n body
  | Some _ | None -> t

(* A bomb or a trap, where he put it. *)
let put_down (t : State.t) thing at =
  State.change t thing (fun its ->
      {
        its with
        carried = false;
        packed_by = None;
        laid = Some t.clock;
        set = true;
        doing = None;
        ticks =
          (match its.man.role with
          | Mission.Thing (Bomb { fuse }) -> fuse
          | Thing (Trap | Uniform | Box _)
          | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _
          | Decoy | Dog _ | Device _ | Wagon _ | Scenery ->
              None);
        before = at;
        man = { its.man with walk = Walk.standing at ~angle:0. };
      })

let pick_up (t : State.t) n thing =
  match State.find t thing with
  | Some its when State.there its && not its.fuse ->
      State.change t thing (fun its ->
          {
            its with
            carried = true;
            packed_by = Some n;
            laid = None;
            ticks = None;
          })
  | Some _ | None -> t

let finish (t : State.t) n deed =
  match (deed : State.deed) with
  | Stabs whom -> Harm.hit t whom ~damage:120 Blade
  | Injects whom -> Harm.hit t whom ~damage:20000 Poison
  | Lays (thing, at) -> put_down t thing at
  | Picks_up thing -> pick_up t n thing
  | Throws at -> Harm.blast t (-1) at ~by:By_little ~radius:150. ~damage:200

let strike (t : State.t) n (body : State.body) =
  match body.deed with
  | None -> t
  | Some (left, deed) when left <= 1 ->
      finish (State.change t n (fun body -> { body with deed = None })) n deed
  | Some (left, deed) ->
      State.change t n (fun body -> { body with deed = Some (left - 1, deed) })

(* A time bomb counts down, and sounds once a second. *)
let tick_down (t : State.t) n (its : State.body) =
  match its.ticks with
  | None -> t
  | Some left ->
      let t =
        if left mod 20 = 0 then State.cue t "TICTAC" (State.place its) else t
      in
      State.change t n (fun its ->
          if left <= 1 then { its with ticks = None; fuse = true }
          else { its with ticks = Some (left - 1) })

(* A trap shuts on the first soldier who treads on it. *)
let snap (t : State.t) n (its : State.body) =
  match its.man.role with
  | Mission.Thing Trap when its.set && State.there its -> (
      let at = State.place its in
      let treads (_, (body : State.body)) =
        State.is_soldier body && State.acts body && State.outside body
        && Option.is_none body.rides
        && State.distance at (State.place body) <= 2. *. State.wide
        && Float.abs ((State.place body).z -. at.z) < 5.
      in
      match List.find_opt treads (People.bindings t.bodies) with
      | None -> t
      | Some (whom, _) ->
          let t =
            State.change (State.cue t "SWITCH" at) n (fun its ->
                { (State.play "PILLAR" Float.infinity its) with set = false })
          in
          Harm.hit t whom ~damage:20000 Trapped)
  | Thing (Trap | Bomb _ | Uniform | Box _)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Dog _ | Device _ | Wagon _ | Scenery ->
      t

(* His uniform goes on when nobody sees him, and is off as soon as someone sees
   him do what no officer would. *)
let dress sights (t : State.t) n (body : State.body) =
  let seen =
    People.exists
      (fun _ men ->
        List.exists (fun (man : Mind.seen) -> Int.equal man.who n) men)
      sights
  in
  match (body.uniform, body.man.disguise) with
  | Wanted, Some { look; _ } when not seen ->
      State.change t n (fun body ->
          {
            body with
            uniform = Worn;
            man = { (Order.stand_up body.man) with animation = look };
          })
  | Wanted, _ ->
      State.change (Harm.refuse t n) n (fun body ->
          { body with uniform = Folded })
  | Worn, _ when seen ->
      let at = State.place body in
      State.change
        (State.noise (State.cue t "ESPIA" at) ~by:n at 300.)
        n
        (fun body ->
          {
            body with
            uniform = Folded;
            man = { body.man with animation = body.plain };
          })
  | (Worn | Without | Folded), _ -> t

(* Who shoots at someone marks him, until that soldier no longer does. *)
let unmark (t : State.t) =
  let aimed_at =
    People.fold
      (fun _ (body : State.body) all ->
        match Option.bind body.mind Mind.aiming_at with
        | Some target -> target :: all
        | None -> all)
      t.bodies []
  in
  {
    t with
    bodies =
      People.mapi
        (fun n (body : State.body) ->
          if body.wanted && not (List.exists (Int.equal n) aimed_at) then
            { body with wanted = false }
          else body)
        t.bodies;
  }

(* A station's explosion goes on, and then it is no more. *)
let burn (t : State.t) n (body : State.body) =
  match (body.man.role, body.burns) with
  | Mission.Station { lasts; after; _ }, Some burnt ->
      if burnt < lasts then t
      else
        let t = State.change t n (fun body -> { body with gone = true }) in
        let t = State.tell t (Gone body.man.name) in
        Option.fold after ~none:t ~some:(State.send t)
  | ( ( Station _ | Commando | Soldier _ | Barrel | Vehicle _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
      _ ) ->
      t

(* A flame a tick for as long as it burns: where, is a guess. *)
let set_alight (t : State.t) n (body : State.body) =
  let flame ~lasts ~wide =
    let t =
      State.change t n (fun body ->
          { body with burns = Option.map (Int.add 1) body.burns })
    in
    match body.burns with
    | Some burnt when burnt < lasts ->
        let some what most =
          float_of_int (Hashtbl.hash (what, n, t.clock) mod 1000)
          /. 1000. *. most
        in
        let at =
          State.towards (State.place body) ~angle:(some `Way 360.)
            ~far:(some `Far wide)
        in
        { t with flames = { at; since = 0. } :: t.flames }
    | Some _ | None -> t
  in
  match body.man.role with
  | Mission.Station { lasts; shape; _ } when Option.is_some body.burns ->
      flame ~lasts
        ~wide:
          (match shape with
          | Ring radius -> Float.max 70. radius
          | Walls rings ->
              List.fold_left
                (fun far (x, y) -> Float.max far (Float.hypot x y))
                0. (List.concat rings))
  | Vehicle { explodes = Some { burning; _ }; _ } when body.dead ->
      flame ~lasts:burning ~wide:45.
  | Station _ | Vehicle _ | Commando | Soldier _ | Barrel | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      t

(* {2 In the snow} *)

let prints_last = 500

(* Not on foot, his are only those of what he drives. *)
let leave_prints (t : State.t) n (body : State.body) =
  let at = State.place body in
  (* His steps can add up to just the distance between two prints, less or more
     a last digit, which is not the same on every processor. *)
  let far = State.distance body.trod at +. 0.000001 in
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
            way = State.facing body.trod at;
            age = 0.;
          }
      else None
    in
    let t = { t with prints = List.filter_map foot feet @ t.prints } in
    State.change t n (fun body -> { body with trod = at })
  in
  match body.man.role with
  | (Mission.Commando | Soldier _)
    when far >= 5.
         && (not (State.disguised body))
         && State.outside body && Option.is_none body.rides ->
      let t = leave [ at ] in
      let last =
        List.find_opt
          (fun (track : State.track) -> Int.equal track.whose n)
          t.tracks
      in
      let is_new =
        match last with
        | None -> true
        | Some { spot; points; _ } ->
            let gone = State.distance spot at in
            gone >= 80.
            || (gone >= 40. && Float.abs (Moves.off_by (angle -. points)) > 10.)
      in
      if State.is_ours body && is_new && Ground.snow t.ground at then
        let track =
          { State.whose = n; spot = at; points = angle; left_at = t.clock }
        in
        { t with tracks = track :: t.tracks }
      else t
  | Vehicle ({ drive = Driven _; _ } as vehicle) when far >= 5. ->
      leave (Vehicles.edges vehicle ~angle at)
  | Commando | Soldier _ | Vehicle _ | Barrel | Station _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      t

(* About as long as the original's takes to sink. *)
let sinks_in = 20

(* Only where nobody could stand. *)
let sink (t : State.t) n (body : State.body) =
  match (body.man.role, body.burns) with
  | Mission.Vehicle { drive = Rowed; explodes = None; _ }, Some since
    when State.there body ->
      let at = State.place body in
      if
        Ground.afloat t.ground at
        && Option.is_none (Ground.stands t.ground at ~step:20.)
      then
        State.change t n (fun body ->
            if since < sinks_in then { body with burns = Some (since + 1) }
            else { body with gone = true })
      else t
  | ( ( Vehicle _ | Station _ | Commando | Soldier _ | Barrel | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
      _ ) ->
      t

(* The map changes in the fourth tick of a station's explosion. *)
let ruins (t : State.t) =
  People.fold
    (fun _ (body : State.body) ruins ->
      match (body.man.role, body.burns) with
      | Mission.Station { ruin; _ }, Some burnt when burnt >= 4 -> ruin @ ruins
      | Device { does = Hollow { change = Some change; _ }; _ }, _ when body.on
        ->
          change :: ruins
      | Device { does = Fence { change; _ }; _ }, _ when body.on ->
          change :: ruins
      | ( ( Station _ | Commando | Soldier _ | Barrel | Vehicle _ | House _
          | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
          _ ) ->
          ruins)
    t.bodies []

(* A unit every two ticks. That it is 80 units is a guess. *)
let sunk (t : State.t) =
  Option.map
    (fun (parts, since) ->
      let deep = Int.min 80 ((t.clock - since) / 2) in
      let _, down = Place.on_map { x = 0.; y = 0.; z = -.float_of_int deep } in
      (parts, down))
    t.sinks

let mans_nest (body : State.body) =
  match body.man.role with
  | Mission.Soldier { weapon = Nest; _ } -> State.acts body
  | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      false

(* The gun of a nest, which points where its gunner does: a cannon turns by
   itself to what he aims at. *)
let turn_guns (t : State.t) =
  let gunners =
    List.filter mans_nest (List.map snd (People.bindings t.bodies))
  in
  let turn gun =
    let its gunner =
      State.distance (State.place gunner) (State.place gun) < 1.
    in
    match (Guns.turret gun, List.find_opt its gunners) with
    | Some ({ shot = Bullets _; _ }, Fixed _), Some gunner ->
        let gun = { gun with gun = Walk.angle gunner.man.walk } in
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
let sound_on (t : State.t) n (body : State.body) =
  if body.sounds && State.there body then
    let place = State.place body in
    let noise =
      {
        State.place;
        radius = 300.;
        by = n;
        decoy = true;
        danger = false;
        blast = false;
      }
    in
    let t = { t with noises = noise :: t.noises } in
    if t.clock mod 30 = 0 then State.cue t "SEGNUELO" place else t
  else t

(* {2 Events} *)

let dies_seen (t : State.t) (body : State.body) =
  (not (List.is_empty (Soldiers.seen_by t body)))
  || Option.fold body.man.watch ~none:false ~some:(fun watch ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      People.exists
        (fun _ other ->
          State.is_soldier other && other.State.dead && State.there other
          && Watch.sees t.ground watch ~at ~body:facing
               { at = State.place other; lying = true; stoops = false })
        t.bodies)

(* What being sent this event does to one alone. *)
let struck (t : State.t) n event =
  let hit damage harm = Harm.hit t n ~damage harm in
  match event with
  | "ELEC" -> (
      match State.find t n with
      | Some body -> State.cue (hit 20 Electric) "CHISPAS" (State.place body)
      | None -> t)
  | "FIRE" -> hit 100 Burnt
  | _ -> t

let heed (t : State.t) (news : State.news) =
  let t = Rules.heard t news in
  match news with
  | Blown _ | Gone _ | Boarded _ -> t
  | Event { name; to_ } ->
      let t = General.hear t name in
      let t = Jobs.told t name in
      let t = Option.fold to_ ~none:t ~some:(fun n -> struck t n name) in
      Calls.deliver t name to_

let hear_news (t : State.t) noises =
  let t = if t.clock = 1 then State.send t "START" else t in
  let due, later = List.partition (fun (left, _) -> left <= 1) t.later in
  let later = List.map (fun (left, event) -> (left - 1, event)) later in
  let t =
    List.fold_left (fun t (_, event) -> State.send t event) { t with later } due
  in
  let t = Calls.listeners (Calls.alarms t noises) noises in
  let news = List.rev t.news in
  List.fold_left heed { t with news = [] } news

let tick (t : State.t) =
  let noises = t.noises in
  let t = { t with noises = []; clock = t.clock + 1 } in
  let t = hear_news t noises in
  let t = Rules.watch t in
  let t =
    each
      (fun t n ->
        match State.find t n with
        | Some ({ fuse = true; _ } as body) -> Harm.explode t n body
        | Some _ | None -> t)
      t
  in
  let t = each (with_acting strike) t in
  let t = each (with_acting tick_down) t in
  let t = each (with_acting snap) t in
  let sights =
    People.filter_map
      (fun _ body ->
        if State.is_soldier body && State.acts body then
          Some (Soldiers.seen_by t body)
        else None)
      t.bodies
  in
  let t = each (with_acting (dress sights)) t in
  let t = each (Soldiers.think noises sights) t in
  let t = each (with_acting (Jobs.on noises (dies_seen t))) t in
  let t = each (with_acting (Dogs.on noises)) t in
  let t = each (with_acting Soldiers.resume) t in
  let t = each (with_acting Calls.asked) t in
  let t =
    each
      (with_acting (fun t n body ->
           match body.burst with
           | Some left when t.clock mod left.every = 0 ->
               Guns.burst t n body left
           | Some _ | None -> t))
      t
  in
  let t =
    each
      (with_acting (fun t n body ->
           if State.busy body || Option.is_some body.cover then t
           else Errands.on_errand t n body))
      t
  in
  let t = each (Indoors.open_and_shut sights) t in
  let t =
    each
      (fun t n ->
        Option.fold (State.find t n) ~none:t ~some:(Errands.fold_up t n))
      t
  in
  let t = each (with_acting Indoors.indoors_on) t in
  let t = each (with_acting Indoors.stay_on) t in
  let t = each (with_acting Calls.out_of_doors) t in
  let t = each (with_acting Machines.on) t in
  let t = turn_guns t in
  let t = each (with_acting sound_on) t in
  let t = each (with_acting Errands.dive_on) t in
  let t = each (with_acting (Errands.hide_on sights)) t in
  let t = each (with_acting Guns.keep_watch) t in
  let t = each (with_acting Vehicles.travel) t in
  (* Until here they were those of the last tick, for who keeps a barrier. *)
  let t = { t with honks = [] } in
  let t = each (with_acting Vehicles.follow_route) t in
  let t = each (with_acting Rails.on) t in
  let t = each (with_acting Guns.on) t in
  let t = Guns.run_torpedoes t in
  let t = each (with_acting Flights.on) t in
  let t = Rules.run_belt t in
  let t = each (with_acting Moves.climb_on) t in
  let t = each (with_acting Vehicles.carry_along) t in
  let t = each (with_acting leave_prints) t in
  let t = each (with_acting Calls.trips) t in
  let t =
    each
      (fun t n ->
        Option.fold (State.find t n) ~none:t ~some:(fun (body : State.body) ->
            sink (set_alight t n body) n body))
      t
  in
  let t = Judge.on (unmark (each (with_acting burn) t)) in
  {
    t with
    siren = Option.map (fun since -> since + 1) t.siren;
    tracks =
      (* Newest first, so the old are all at the end. *)
      (if t.clock mod 20 > 0 then t.tracks
       else
         List.filter
           (fun (track : State.track) -> t.clock - track.left_at < prints_last)
           t.tracks);
    bodies =
      People.map
        (fun (body : State.body) ->
          {
            body with
            rest = Int.max 0 (body.rest - 1);
            busy_for =
              (* Who has got out of a train's way. *)
              (if State.is_soldier body && Option.is_none body.man.job then
                 Int.max 0 (body.busy_for - 1)
               else body.busy_for);
            before = State.place body;
          })
        t.bodies;
  }

let pass_for ticks (t : State.t) =
  let on (body : State.body) =
    let doing =
      Option.bind body.doing (fun move ->
          let since = move.since +. ticks in
          if since >= move.lasts then None else Some { move with since })
    in
    let body =
      if State.acts body && State.there body && not (State.busy body) then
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
      (fun (blast : blast) ->
        let since = blast.since +. ticks in
        if since > 40. then None else Some { blast with since })
      t.blasts
  in
  let flames =
    List.filter_map
      (fun (flame : State.blast) ->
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

let rec pass ticks (t : State.t) =
  let left = 1. -. t.part in
  if ticks < left then pass_for ticks t
  else pass (ticks -. left) { (tick (pass_for left t)) with part = 0. }

let after ticks (t : State.t) =
  let t = pass ticks t in
  { t with heard = t.cues; cues = []; said = List.rev t.says; says = [] }

let cues (t : State.t) = t.heard
let said (t : State.t) = t.said
let blasts (t : State.t) = t.blasts
let flames (t : State.t) = t.flames
let clock (t : State.t) = t.clock
let torpedoes (t : State.t) = t.torpedoes
let craters (t : State.t) = t.craters
let prints (t : State.t) = t.prints

let at_hand (t : State.t) n (body : State.body) =
  match (body.indoors, Vehicles.vehicle_of t body) with
  | None, None -> Kit.at_hand t n body
  | Some _, _ -> [ Kit.photograph ]
  | None, Some (_, _, vehicle, _) ->
      (* He can dive from a small boat. *)
      let dives (vehicle : Mission.vehicle) =
        match vehicle.drive with
        | Rowed -> true
        | Driven _ | Tracked _ | Motorcycle | Launch | Submarine | Railed _
        | Cabin _ | Flown _ | Fixed _ ->
            false
      in
      Kit.photograph
      :: List.filter
           (fun thing -> dives vehicle && String.equal thing Kit.diving_gear)
           body.things

let worked (t : State.t) (body : State.body) =
  match body.man.role with
  | Mission.Device { does; _ } -> (
      match does with
      | Switch _ | Works _ -> if body.on then 1 else 0
      | Ladder { hangs = true; _ } -> Device.takes does
      | Panel ->
          People.fold
            (fun _ (other : State.body) found ->
              match other.man.role with
              | Mission.Device { does = Lock { panels; _ }; _ }
                when List.exists (String.equal body.man.name) panels ->
                  other.moves
              | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _
              | House _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
                  found)
            t.bodies 0
      | Telephone _ | Barrier _ | Crossing _ | Gate _ | Lock _ | Bridge _
      | Petrol _ | Hollow _ | Mine | Fence _
      | Ladder { hangs = false; _ }
      | Relay _ | Cell _ ->
          body.moves)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Thing _ | Dog _ | Wagon _ | Scenery ->
      0

let people (t : State.t) =
  List.filter_map
    (fun (number, body) ->
      if State.there body then
        Some
          {
            number;
            one = body.man;
            health = float_of_int body.life /. float_of_int body.full;
            alive = not body.dead;
            aims_at = Option.bind body.mind Mind.aiming_at;
            aboard = Option.is_some body.rides;
            covered = Option.is_some (Harm.shelter t body);
            indoors = Option.is_some body.indoors;
            things = at_hand t number body;
            counts =
              List.filter_map
                (fun thing ->
                  Option.map
                    (fun count -> (thing, count))
                    (Kit.count t number body thing))
                (at_hand t number body);
            move = body.doing;
            tool = body.held;
            gun = Option.map (fun _ -> body.gun) (Guns.turret body);
            worked = worked t body;
            load =
              Option.map
                (fun (load : State.body) -> load.man.role)
                (Option.bind body.carries (State.find t));
          }
      else None)
    (People.bindings t.bodies)

let outcome (t : State.t) =
  Option.map (fun (verdict : State.verdict) -> verdict.outcome) t.verdict

let why (t : State.t) =
  Option.fold t.verdict ~none:"" ~some:(fun (verdict : State.verdict) ->
      verdict.why)

let merit = Judge.merit
let write = Keep.write
let read = Keep.read
let submitting (t : State.t) submits = { t with submits }

let sees (t : State.t) n at =
  match State.find t n with
  | Some ({ man = { watch = Some watch; walk; _ }; _ } as body)
    when State.acts body && State.outside body ->
      Watch.sees t.ground watch ~at:(Walk.at walk) ~body:(Walk.angle walk)
        { at; lying = false; stoops = false }
  | Some _ | None -> false

(* 25 seconds of it. *)
let siren (t : State.t) =
  Option.bind t.siren (fun since ->
      let loud = 0.75 -. (0.0015 *. float_of_int since) in
      if loud > 0. && Option.is_none t.verdict then Some loud else None)

let sparks (t : State.t) = if State.has_sparks t then t.mission.sparks else []
