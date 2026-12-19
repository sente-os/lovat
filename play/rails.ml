module Place = Formats.Place
module People = State.People

(* {1 Trains} *)

(* Slower than this one hurts nobody. *)
let harmless = 3.5
let looks_ahead = 400.

(* How a soldier in its way gets out of it: to the side he is on. *)
let warn (t : State.t) at ~angle =
  let turn = angle *. Float.pi /. 180. in
  {
    t with
    bodies =
      People.map
        (fun (body : State.body) ->
          let place = State.place body in
          let x = place.x -. (at : Place.t).x and y = place.y -. at.y in
          let along = (x *. cos turn) +. (y *. sin turn) in
          let across = (y *. cos turn) -. (x *. sin turn) in
          if
            State.is_soldier body && State.acts body && State.outside body
            && Option.is_none body.rides && body.busy_for = 0 && along > 0.
            && along < looks_ahead
            && Float.abs across < 50.
            && Option.is_none (Option.bind body.mind Mind.aiming_at)
          then
            let side = if across < 0. then -90. else 90. in
            let off =
              State.towards place ~angle:(angle +. side)
                ~far:(Float.max 15. (50. -. Float.abs across))
            in
            match Ground.stands t.ground off ~step:35. with
            | Some off when Walk.on_its_way body.man.walk ->
                let walk =
                  Walk.at_speed 3. (Walk.detour [ off ] body.man.walk)
                in
                { body with busy_for = 60; man = { body.man with walk } }
            | Some off ->
                let angle = Walk.angle body.man.walk in
                let walk =
                  Walk.along
                    [
                      { (Walk.stop off) with wait = 60. };
                      { (Walk.stop place) with angle = Some angle };
                    ]
                    Stay ~speed:3. ~from:place ~angle
                in
                { body with busy_for = 60; man = { body.man with walk } }
            | None -> body
          else body)
        t.bodies;
  }

(* Broken track, as far ahead as it needs to stop. *)
let broken_ahead (t : State.t) at ~angle =
  let turn = angle *. Float.pi /. 180. in
  People.exists
    (fun _ (body : State.body) ->
      match Machines.device body with
      | Some (Hollow _) when body.on ->
          let place = State.place body in
          let x = place.x -. (at : Place.t).x and y = place.y -. at.y in
          let along = (x *. cos turn) +. (y *. sin turn) in
          let across = (y *. cos turn) -. (x *. sin turn) in
          along > 0. && along < looks_ahead && Float.abs across < 60.
      | Some
          ( Hollow _ | Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _
          | Gate _ | Lock _ | Bridge _ | Petrol _ | Mine | Fence _ | Ladder _
          | Relay _ | Cell _ | Panel )
      | None ->
          false)
    t.bodies

let run_over (t : State.t) n (vehicle : Mission.vehicle) ~damage at ~angle =
  List.fold_left
    (fun t (other, (body : State.body)) ->
      if Harm.is_living body then Harm.hit t other ~damage Harm.Crushed else t)
    t
    (Vehicles.in_the_way t n vehicle ~angle at)

let train (t : State.t) n (body : State.body) (vehicle : Mission.vehicle) ~gains
    walk =
  let from = State.place body in
  let keep (t : State.t) walk ~pace =
    State.change t n (fun body ->
        {
          body with
          pace;
          drives = Some walk;
          man =
            {
              body.man with
              walk = Walk.standing (Walk.at walk) ~angle:(Walk.angle walk);
            };
        })
  in
  match Walk.heading walk with
  | None -> keep t (Walk.after 1. walk) ~pace:0.
  | Some (goal, speed) ->
      let far = State.distance from goal in
      let angle =
        if far > 1. then State.facing from goal else Walk.angle walk
      in
      let stops = broken_ahead t from ~angle in
      let pace =
        if stops then Float.max 0. (body.pace -. 0.5)
        else Float.min speed (body.pace +. gains)
      in
      if stops && pace < 1. then
        State.change (State.cue t "TRENFREN" from) n (fun body ->
            { body with pace = 0.; drives = None })
      else if far <= pace then keep t (Walk.arrived walk) ~pace
      else
        let t = if t.clock mod 20 = 0 then State.cue t "TREN" from else t in
        let t =
          if body.pace <= 9. && pace > 9. then State.cue t "BOCINA" from else t
        in
        let part = pace /. far in
        let on a b = a +. ((b -. a) *. part) in
        let next =
          {
            Place.x = on from.x goal.x;
            y = on from.y goal.y;
            z = on from.z goal.z;
          }
        in
        let t =
          if pace > 1. && t.clock mod 5 = 0 then warn t from ~angle else t
        in
        let t =
          match vehicle.crushes with
          | Some damage when pace >= harmless ->
              run_over t n vehicle ~damage next ~angle
          | Some _ | None -> t
        in
        keep t (Walk.moved_to next ~angle walk) ~pace

(* {1 A cabin on a cable, or a cart on its rail} *)

let cabin (t : State.t) n (body : State.body) (vehicle : Mission.vehicle)
    (one, other) ~after =
  let from = State.place body in
  let off (a : Place.t) = Float.hypot (State.distance from a) (from.z -. a.z) in
  match (body.bound, Vehicles.riders t n) with
  | Some goal, _ ->
      let far = off goal in
      let speed = vehicle.speed in
      if far <= speed then
        State.change t n (fun body ->
            {
              body with
              bound = None;
              (* Until they have got out, and in again. *)
              moves = -1;
              man =
                {
                  body.man with
                  walk = Walk.standing goal ~angle:(Walk.angle body.man.walk);
                };
            })
      else
        let part = speed /. far in
        let on a b = a +. ((b -. a) *. part) in
        let next =
          {
            Place.x = on from.x goal.x;
            y = on from.y goal.y;
            z = on from.z goal.z;
          }
        in
        let t =
          match vehicle.crushes with
          | Some damage when damage > 0 && speed >= harmless ->
              run_over t n vehicle ~damage next
                ~angle:(Walk.angle body.man.walk)
          | Some _ | None -> t
        in
        State.change t n (fun body ->
            {
              body with
              man =
                {
                  body.man with
                  walk = Walk.standing next ~angle:(Walk.angle body.man.walk);
                };
            })
  | None, [] -> State.change t n (fun body -> { body with moves = 0 })
  | None, _ :: _ when body.moves < 0 -> t
  | None, _ :: _ when body.moves < after ->
      State.change t n (fun body -> { body with moves = body.moves + 1 })
  | None, _ :: _ ->
      let goal = if off one > off other then one else other in
      State.change t n (fun body -> { body with bound = Some goal })

(* {1 What a locomotive draws} *)

let wagon (t : State.t) n (_ : State.body) ~behind ~by ~damage =
  match State.by_name t behind with
  | Some (drawn_by, its) when not its.gone ->
      let angle = Walk.angle its.man.walk in
      let at = State.towards (State.place its) ~angle ~far:by in
      let t =
        State.change t n (fun body ->
            { body with man = { body.man with walk = Walk.standing at ~angle } })
      in
      if its.pace < 3. then t
      else
        People.fold
          (fun other (body : State.body) t ->
            if
              other <> drawn_by && Harm.is_living body && State.acts body
              && State.outside body && Option.is_none body.rides
              && State.distance at (State.place body) <= 45.
              && Float.abs ((State.place body).z -. at.z) < 40.
            then Harm.hit t other ~damage Harm.Crushed
            else t)
          t.bodies t
  | Some _ | None -> t

let on (t : State.t) n (body : State.body) =
  match body.man.role with
  | Mission.Vehicle ({ drive = Railed { gains }; _ } as vehicle) ->
      Option.fold body.drives ~none:t ~some:(train t n body vehicle ~gains)
  | Vehicle ({ drive = Cabin { ends; after }; _ } as vehicle) ->
      cabin t n body vehicle ends ~after
  | Wagon { behind; by; damage } -> wagon t n body ~behind ~by ~damage
  | Vehicle
      {
        drive =
          ( Rowed | Driven _ | Tracked _ | Motorcycle | Launch | Submarine
          | Flown _ | Fixed _ );
        _;
      }
  | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Scenery ->
      t
