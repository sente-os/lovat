module Place = Formats.Place
module People = State.People

(* {2 In a vehicle} *)

let riders (t : State.t) vehicle =
  List.filter_map
    (fun (n, (body : State.body)) ->
      match body.rides with
      | Some (its, seat) when Int.equal its vehicle && State.acts body ->
          Some (n, seat)
      | Some _ | None -> None)
    (People.bindings t.bodies)

let can_drive (body : State.body) (vehicle : Mission.vehicle) =
  Option.fold vehicle.needs ~none:false ~some:(fun skill ->
      List.exists (String.equal skill) body.man.skills)

let on_water (vehicle : Mission.vehicle) =
  match vehicle.drive with
  | Rowed | Launch | Submarine -> true
  | Driven _ | Tracked _ | Motorcycle | Railed _ | Cabin _ | Flown | Fixed _ ->
      false

(* An enemy in it keeps the player's men out. *)
let hostile (t : State.t) number =
  let its_gunner (body : State.body) =
    match (body.man.role, State.find t number) with
    | Mission.Soldier { weapon = Nest; _ }, Some gun ->
        State.is_gun gun
        && State.distance (State.place gun) (State.place body) < 2.
    | ( ( Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _
        | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
        _ ) ->
        false
  in
  People.exists
    (fun _ (body : State.body) ->
      State.is_soldier body && State.acts body
      && (Option.fold body.rides ~none:false ~some:(fun (its, _) ->
              Int.equal its number)
         || its_gunner body))
    t.bodies

let driver (t : State.t) number vehicle =
  List.find_map
    (fun (n, seat) ->
      match State.find t n with
      | Some body when seat = 0 && can_drive body vehicle -> Some n
      | Some _ | None -> None)
    (riders t number)

let seated (its : State.body) (seat : Mission.seat) =
  let angle = Walk.angle its.man.walk in
  let at = State.towards (State.place its) ~angle ~far:seat.ahead in
  Walk.standing (State.towards at ~angle:(angle +. 90.) ~far:seat.aside) ~angle

(* One who can drive it sits first, and whoever sat there moves. *)
let board (t : State.t) n ~vehicle:number =
  match (State.find t n, State.find t number) with
  | Some body, Some ({ man = { role = Vehicle vehicle; _ }; _ } as its)
    when State.acts its
         && (not (State.is_ours body && hostile t number))
         && (can_drive body vehicle || not (State.is_gun its)) -> (
      let t =
        if State.is_ours body then State.tell t (Boarded its.man.name) else t
      in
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
            State.change t n (fun body ->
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
let ashore (t : State.t) (body : State.body) (its : State.body) vehicle
    (seat : Mission.seat) ~towards:goals =
  let from = State.place its and ahead = Walk.angle its.man.walk in
  let radius = State.girth vehicle in
  let out angle =
    let spot = State.towards from ~angle ~far:((2. *. State.wide) +. radius) in
    Option.bind (Ground.stands t.ground spot ~step:35.) (fun spot ->
        let man = { body.man with walk = Walk.standing spot ~angle } in
        let there goal =
          State.distance spot goal <= 1.
          || Option.is_some (Ground.way t.ground ~from:spot goal)
        in
        if List.is_empty goals || List.exists there goals then Some man
        else None)
  in
  List.find_map
    (fun n -> out (ahead +. seat.out +. (3. *. float_of_int n)))
    (List.init 120 Fun.id)

let set_out (t : State.t) number at ~run =
  State.change t number (fun body ->
      { body with bound = Some at; hurries = run; stuck = 0 })

let vehicle_of (t : State.t) (body : State.body) =
  Option.bind body.rides (fun (number, seat) ->
      match State.find t number with
      | Some ({ man = { role = Vehicle vehicle; _ }; _ } as its) ->
          Option.map
            (fun seat -> (number, its, vehicle, seat))
            (List.nth_opt vehicle.seats seat)
      | Some _ | None -> None)

(* None gets out of one that goes. *)
let get_out (t : State.t) n ~towards =
  match State.find t n with
  | None -> None
  | Some body -> (
      match vehicle_of t body with
      | Some (_, ({ bound = None; _ } as its), vehicle, seat) ->
          Option.map
            (fun man ->
              State.change t n (fun body -> { body with man; rides = None }))
            (ashore t body its vehicle seat ~towards)
      | Some (_, { bound = Some _; _ }, _, _) | None -> None)

(* Out of a boat he gets where he can walk on from there, unless he is to row
   it. On land a click is for whoever drives. *)
let go_by_vehicle (t : State.t) n ~run ~water places =
  match Option.bind (State.find t n) (vehicle_of t) with
  | None -> t
  | Some (number, _, vehicle, _) -> (
      let out =
        match places with
        | _ :: _ when on_water vehicle -> get_out t n ~towards:places
        | _ :: _ | [] -> None
      in
      match (out, Option.to_list water @ places) with
      | Some t, _ -> Moves.walk t [ n ] ~run places
      | None, at :: _
        when Option.equal Int.equal (driver t number vehicle) (Some n) ->
          set_out t number at ~run
      | None, _ -> t)

(* Its two sides are rowed apart, neither faster than 5. *)
let row ~from ~ahead ~speed bound =
  let far = State.distance from bound in
  let off = Moves.off_by (State.facing from bound -. ahead) in
  let back = Float.abs off > 135. && far < 120. in
  let off = if back then Moves.off_by (off +. 180.) else off in
  let more = 30. *. Float.abs off *. Float.pi /. 180. in
  let part = Float.min 1. (5. /. (speed +. more)) in
  let on = if back then -.speed *. part else speed *. part in
  ( State.towards from ~angle:ahead ~far:on,
    ahead +. (off *. part),
    Float.abs off )

(* A degree a tick for each unit of its speed, and 10 at most: asked for more it
   goes the slower. That this is in proportion to the angle is a guess. *)
let drive (vehicle : Mission.vehicle) ~reverses ~from ~ahead ~speed bound =
  let far = State.distance from bound in
  let off = Moves.off_by (State.facing from bound -. ahead) in
  let back = Float.abs off > reverses && far > State.girth vehicle /. 2. in
  let off = if back then Moves.off_by (off +. 180.) else off in
  let most = Float.min 10. speed in
  let turn = Float.max (-.most) (Float.min most off) in
  let part = Float.min 1. (most /. Float.max 0.01 (Float.abs off)) in
  let on = if back then -.speed *. part else speed *. part in
  let angle = ahead +. turn in
  (State.towards from ~angle ~far:on, angle, 0.)

(* Its two tracks run apart, each no faster than a quarter of its width. *)
let tracks (vehicle : Mission.vehicle) ~reverses ~from ~ahead ~speed bound =
  let radius = State.girth vehicle in
  let far = State.distance from bound in
  let off = Moves.off_by (State.facing from bound -. ahead) in
  let back = Float.abs off > reverses && far > radius /. 2. in
  let off = if back then Moves.off_by (off +. 180.) else off in
  let most = radius /. 4. in
  let held speed = Float.max (-.most) (Float.min most speed) in
  let more = radius *. off *. Float.pi /. 180. in
  let on = if back then -.speed else speed in
  let left = held (on -. more) and right = held (on +. more) in
  let angle =
    ahead +. ((right -. left) /. (2. *. radius) *. 180. /. Float.pi)
  in
  (State.towards from ~angle ~far:((left +. right) /. 2.), angle, 0.)

(* Where it is a tick later on its way there, and how far it still has to turn.
   How fast an engine turns a boat is a guess. *)
let steer (vehicle : Mission.vehicle) ~from ~ahead ~speed bound =
  match vehicle.drive with
  | Rowed -> row ~from ~ahead ~speed bound
  | Driven { reverses } -> drive vehicle ~reverses ~from ~ahead ~speed bound
  | Motorcycle -> drive vehicle ~reverses:360. ~from ~ahead ~speed bound
  | Tracked { reverses } -> tracks vehicle ~reverses ~from ~ahead ~speed bound
  | Launch | Submarine -> drive vehicle ~reverses:360. ~from ~ahead ~speed bound
  | Railed _ | Cabin _ | Flown | Fixed _ -> (from, ahead, 0.)

(* Its corners and the middles of its sides. *)
let edges (vehicle : Mission.vehicle) ~angle at =
  match vehicle.outline with
  | Round _ -> [ at ]
  | Box { ahead; behind; aside } ->
      List.concat_map
        (fun far ->
          let at = State.towards at ~angle ~far in
          List.map
            (fun far -> State.towards at ~angle:(angle +. 90.) ~far)
            [ -.aside; aside ])
        [ ahead; 0.; -.behind ]

(* Where it is then, if it fits there. It climbs steps of three tenths of its
   height, and goes down steps of half of it. *)
let fits (t : State.t) (vehicle : Mission.vehicle) ~angle (at : Place.t) =
  match vehicle.drive with
  | Rowed | Launch | Submarine ->
      if Ground.afloat t.ground at then Some at else None
  | Railed _ | Cabin _ | Flown | Fixed _ -> None
  | Driven _ | Tracked _ | Motorcycle ->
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
let in_the_way (t : State.t) n (vehicle : Mission.vehicle) ~angle at =
  List.filter_map
    (fun (other, (body : State.body)) ->
      let solid =
        match body.man.role with
        | Mission.Commando | Soldier _ | Barrel -> State.acts body
        | Vehicle _ -> other <> n
        | Station _ | House _ | Decoy | Thing _ | Dog _ | Device _ | Wagon _
        | Scenery ->
            false
      in
      if
        solid && State.outside body && Option.is_none body.rides
        && Float.abs ((State.place body).z -. (at : Place.t).z) < 40.
        && State.off_side vehicle ~at ~angle (State.place body)
           < Harm.width body ~from:at
      then Some (other, body)
      else None)
    (People.bindings t.bodies)

(* Run over, at more than the half of its two speeds; else they stop it. *)
let run_over (t : State.t) (vehicle : Mission.vehicle) ~speed others =
  match vehicle.crushes with
  | Some damage when speed >= (vehicle.speed +. vehicle.fast) /. 2. ->
      let soft, hard =
        List.partition
          (fun (_, (body : State.body)) ->
            match body.man.role with
            | Commando | Soldier _ -> true
            | Barrel | Vehicle _ | Station _ | House _ | Decoy | Thing _ | Dog _
            | Device _ | Wagon _ | Scenery ->
                false)
          others
      in
      ( List.fold_left
          (fun t (other, _) -> Harm.hit t other ~damage Crushed)
          t soft,
        List.is_empty hard )
  | Some _ | None -> (t, List.is_empty others)

(* How long the sound of its engine is. *)
let engine = 30

let has_engine (vehicle : Mission.vehicle) =
  match vehicle.drive with
  | Driven _ | Tracked _ | Motorcycle | Launch | Submarine -> true
  | Rowed | Railed _ | Cabin _ | Flown | Fixed _ -> false

let travel (t : State.t) n (body : State.body) =
  match (body.man.role, body.bound) with
  | Mission.Vehicle vehicle, Some bound
    when Option.is_some (driver t n vehicle) && Option.is_none body.drives -> (
      let speed = if body.hurries then vehicle.fast else vehicle.speed in
      let from = State.place body in
      let far = State.distance from bound in
      if far *. far < (speed *. speed) +. 64. then
        State.change t n (fun body -> { body with bound = None })
      else
        let ahead = Walk.angle body.man.walk in
        let next, angle, to_turn = steer vehicle ~from ~ahead ~speed bound in
        let t =
          if t.clock mod engine = 0 && has_engine vehicle then
            State.cue t "CAMION" from
          else t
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
            State.change t n (fun body ->
                let walk = Walk.standing next ~angle in
                { body with man = { body.man with walk }; stuck = 0 })
        | true, None | false, (Some _ | None) ->
            let t =
              match vehicle.crushes with
              | Some _ ->
                  Machines.break_barrier t next
                    ~reach:(State.girth vehicle +. 20.)
              | None -> t
            in
            State.change t n (fun body ->
                let stuck = body.stuck + 1 in
                let angle = if on_water vehicle then angle else ahead in
                {
                  body with
                  man = { body.man with walk = Walk.standing from ~angle };
                  stuck;
                  (* A boat turns on the spot for as long as it has to. *)
                  bound =
                    (if stuck >= 3 && to_turn < 30. then None else Some bound);
                }))
  | Vehicle _, Some _ ->
      State.change t n (fun body -> { body with bound = None })
  | ( ( Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
      _ ) ->
      t

(* {2 On a route} *)

(* Whose route it is on: its own, or that of who drives it. *)
let guided (t : State.t) n (body : State.body) =
  match body.drives with
  | Some walk -> Some (n, walk)
  | None ->
      List.find_map
        (fun (rider, seat) ->
          match State.find t rider with
          | Some { drives = Some walk; _ } when seat = 0 -> Some (rider, walk)
          | Some _ | None -> None)
        (riders t n)

(* A gunner who has somebody in sight stops it. *)
let held_up (t : State.t) n =
  List.exists
    (fun (rider, _) ->
      match State.find t rider with
      | Some { mind = Some mind; _ } -> not (Mind.calm mind)
      | Some { mind = None; _ } | None -> false)
    (riders t n)

(* How long one waits for who stands in its way. *)
let patience = 100

(* On a route it goes where the route goes, over any ground but what is shut
   before it, where it sounds its horn. *)
let ride (t : State.t) n (body : State.body) (vehicle : Mission.vehicle)
    (whose, walk) =
  let from = State.place body and ahead = Walk.angle body.man.walk in
  let keep walk t =
    State.change t whose (fun body -> { body with drives = Some walk })
  in
  let stand ?(stuck = 0) at ~angle t =
    State.change t n (fun body ->
        {
          body with
          stuck;
          man = { body.man with walk = Walk.standing at ~angle };
        })
  in
  let walk = Walk.moved_to from ~angle:ahead walk in
  match Walk.heading walk with
  | None ->
      (* It waits, or begins again somewhere else. *)
      let walk = Walk.after 1. walk in
      keep walk (stand (Walk.at walk) ~angle:(Walk.angle walk) t)
  | Some (goal, speed) ->
      let far = State.distance from goal in
      if far *. far < (speed *. speed) +. 64. then keep (Walk.arrived walk) t
      else
        let next, angle, _ = steer vehicle ~from ~ahead ~speed goal in
        let gone = State.distance from next in
        let next =
          match Ground.stands t.ground next ~step:30. with
          | Some on_it when not (on_water vehicle) -> on_it
          | Some _ | None ->
              {
                next with
                z = from.z +. ((goal.z -. from.z) *. Float.min 1. (gone /. far));
              }
        in
        let shut =
          List.exists
            (fun (other : State.body) ->
              match other.man.role with
              | Device
                  {
                    does =
                      ( Barrier { part = Some (x, y); _ }
                      | Lock { part = Some (x, y); _ }
                      | Gate { part = Some (x, y); _ } );
                    _;
                  } ->
                  let spot = { next with x; y } in
                  (not other.gone) && (not other.on)
                  && State.distance from spot < State.girth vehicle +. 60.
                  && State.distance next spot < State.distance from spot
              | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _
              | House _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
                  false)
            (List.map snd (People.bindings t.bodies))
        in
        if shut then
          let honks =
            if List.exists (Int.equal n) t.honks then t.honks else n :: t.honks
          in
          let t = if t.clock mod 50 = 0 then State.cue t "CLXN" from else t in
          stand from ~angle:ahead { t with honks }
        else
          let t =
            if t.clock mod engine = 0 && has_engine vehicle then
              State.cue t "CAMION" from
            else t
          in
          let held = in_the_way t n vehicle ~angle:ahead from in
          let before =
            List.filter
              (fun (other, _) ->
                not (List.exists (fun (was, _) -> Int.equal was other) held))
              (in_the_way t n vehicle ~angle next)
          in
          let t, free = run_over t vehicle ~speed before in
          let by_a_vehicle =
            List.exists (fun (_, body) -> Harm.is_vehicle body) before
          in
          if free || (body.stuck > patience && not by_a_vehicle) then
            keep (Walk.moved_to next ~angle walk) (stand next ~angle t)
          else stand from ~angle:ahead ~stuck:(body.stuck + 1) t

let follow_route (t : State.t) n (body : State.body) =
  match (body.man.role, guided t n body) with
  | ( Mission.Vehicle { drive = Railed _ | Cabin _ | Flown | Fixed _; _ },
      (Some _ | None) ) ->
      t
  | Vehicle vehicle, Some (whose, walk)
    when List.is_empty (Walk.asks walk) && not (held_up t n) ->
      ride t n body vehicle (whose, walk)
  | ( ( Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
      _ ) ->
      t

(* Whoever is in it goes where it goes. *)
let carry_along (t : State.t) n (body : State.body) =
  match vehicle_of t body with
  | None -> t
  | Some (_, its, _, seat) ->
      State.change t n (fun body ->
          { body with man = { body.man with walk = seated its seat } })
