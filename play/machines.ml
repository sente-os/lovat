module Place = Formats.Place
module People = State.People

let device (body : State.body) =
  match body.man.role with
  | Mission.Device { does; _ } -> Some does
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Thing _ | Dog _ | Wagon _ | Scenery ->
      None

let turn (t : State.t) n ~open_ =
  State.change t n (fun body -> { body with wants = open_ })

let turn_named t name ~open_ =
  Option.fold (State.by_name t name) ~none:t ~some:(fun (n, _) ->
      turn t n ~open_)

(* Twenty rings, one a second. *)
let rings = 400

(* {1 Worked by a man} *)

let is_jail (body : State.body) =
  match body.man.role with
  | Mission.House { jail; _ } -> jail
  | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | Decoy
  | Thing _ | Dog _ | Wagon _ | Scenery ->
      false

let can_work (body : State.body) (target : State.body) =
  State.there target
  && Option.is_none body.carries
  &&
  match device target with
  | Some
      (Switch _ | Works _ | Telephone _ | Barrier _ | Lock _ | Ladder _ | Cell _)
    ->
      true
  | Some (Gate { opens = None; _ }) -> true
  | Some (Fence _) ->
      Option.equal String.equal body.held (Some Kit.cutters) && not target.on
  | Some (Gate { opens = Some _; _ })
  | Some (Crossing _ | Bridge _ | Petrol _ | Hollow _ | Mine | Relay _ | Panel)
    ->
      false
  | None -> is_jail target

let throw_switch (t : State.t) n (its : State.body) =
  let t = State.cue t "SWITCH" (State.place its) in
  match device its with
  | Some (Switch { on; off; _ }) ->
      let now = not its.on in
      let t = State.change t n (fun its -> { its with on = now }) in
      Option.fold (if now then on else off) ~none:t ~some:(State.send t)
  | Some (Works target) -> (
      let t = State.change t n (fun its -> { its with on = not its.on }) in
      match State.by_name t target with
      | None -> t
      | Some (other, thing) -> (
          match device thing with
          (* It burns once. *)
          | Some (Petrol _) when Option.is_none thing.burns ->
              State.change t other (fun thing ->
                  { thing with on = not thing.on; moves = 0 })
          | Some (Petrol _) -> t
          | Some
              ( Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _
              | Gate _ | Lock _ | Bridge _ | Hollow _ | Mine | Fence _
              | Ladder _ | Relay _ | Cell _ | Panel )
          | None ->
              turn t other ~open_:(not thing.wants)))
  | Some
      ( Telephone _ | Barrier _ | Crossing _ | Gate _ | Lock _ | Bridge _
      | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _ | Relay _ | Cell _
      | Panel )
  | None ->
      t

(* Those in a prison whose door one of the player's men has opened. *)
let free (t : State.t) is =
  {
    t with
    bodies =
      People.map
        (fun (body : State.body) ->
          if body.captive && is body then { body with captive = false }
          else body)
        t.bodies;
  }

(* Up a ladder from its foot, or down from its top: the nearer. *)
let climb (t : State.t) n (body : State.body) ~(bottom : Place.t)
    ~(top : Place.t) =
  let from = State.place body in
  let off (end_ : Place.t) =
    State.distance from end_ +. Float.abs (from.z -. end_.z)
  in
  let up = off bottom <= off top in
  State.change t n (fun body ->
      {
        body with
        legs = Climb { foot = bottom; top; up } :: body.legs;
        errand = None;
        held = None;
      })

(* With the current on, nothing is cut. *)
let cut (t : State.t) on (its : State.body) (x, y) =
  if State.has_current t then t
  else
    let at = State.place its in
    let t = State.change t on (fun its -> { its with on = true }) in
    {
      (State.cue t "SWITCH" at) with
      ground = Ground.opened t.ground { at with x; y } ~open_:true;
    }

let work (t : State.t) n ~on =
  match (State.find t n, State.find t on) with
  | Some body, Some its -> (
      match device its with
      | Some (Switch _ | Works _) -> throw_switch t on its
      | Some (Telephone other) ->
          if its.rings > 0 then
            State.change t on (fun its -> { its with rings = 0 })
          else
            Option.fold (State.by_name t other) ~none:t ~some:(fun (other, _) ->
                State.change t other (fun its -> { its with rings }))
      | Some (Barrier _ | Lock _ | Gate _) ->
          let t = turn t on ~open_:(not its.wants) in
          let unmasks =
            match device its with
            | Some (Gate { unmasks; _ }) -> unmasks
            | Some
                ( Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _
                | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _
                | Ladder _ | Relay _ | Cell _ | Panel )
            | None ->
                false
          in
          if unmasks && State.disguised body then
            State.change t n (fun body ->
                {
                  body with
                  uniform = Folded;
                  man = { body.man with animation = body.plain };
                })
          else t
      | Some (Cell { gate; _ }) -> turn_named t gate ~open_:true
      | Some (Fence { part; _ }) -> cut t on its part
      | Some (Ladder { bottom; top; hangs }) ->
          if hangs || its.on then climb t n body ~bottom ~top
          else if (State.place body).z > (bottom.z +. top.z) /. 2. then
            (* He lets it down from above. *)
            State.change t on (fun its -> { its with on = true })
          else Harm.refuse t n
      | None when is_jail its ->
          let inside (body : State.body) =
            Option.fold body.indoors ~none:false
              ~some:(fun (stay : State.stay) -> Int.equal stay.house on)
          in
          let freed =
            List.filter_map
              (fun (n, body) ->
                if body.State.captive && inside body then Some n else None)
              (People.bindings t.bodies)
          in
          Doors.order_out (free t inside) freed ~run:false
            (Doors.doorsteps t its)
      | Some
          (Crossing _ | Bridge _ | Petrol _ | Hollow _ | Mine | Relay _ | Panel)
      | None ->
          t)
  | Some _, None | None, (Some _ | None) -> t

(* Where one stands to work it. *)
let places (t : State.t) (its : State.body) =
  let at = State.place its in
  let round at far =
    List.filter_map
      (fun n ->
        Ground.stands t.ground ~step:35.
          (State.towards at ~angle:(22.5 *. float_of_int n) ~far))
      (List.init 16 Fun.id)
  in
  match device its with
  | Some (Ladder { bottom; top; hangs = _ }) ->
      (* The nearer may be one he cannot walk to. *)
      (bottom :: round bottom 15.) @ (top :: round top 15.)
  | Some (Barrier { control = Some control; _ }) -> control :: round control 15.
  (* In front of it, or behind, as near as its wire lets him. *)
  | Some (Fence _) -> round at 25. @ round at 33. @ round at 41.
  | Some
      ( Switch _ | Works _ | Telephone _
      | Barrier { control = None; _ }
      | Crossing _ | Gate _ | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine
      | Relay _ | Cell _ | Panel )
  | None ->
      (at :: round at 20.) @ round at 40. @ round at 60.

let within_reach (body : State.body) (its : State.body) =
  let from = State.place body in
  let near (at : Place.t) far =
    State.distance from at <= far && Float.abs (from.z -. at.z) <= 40.
  in
  match device its with
  | Some (Ladder { bottom; top; hangs = _ }) -> near bottom 22. || near top 22.
  | Some (Barrier { control = Some control; _ }) ->
      near control 22. || near (State.place its) 45.
  | Some
      ( Switch _ | Works _ | Telephone _
      | Barrier { control = None; _ }
      | Crossing _ | Gate _ | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine
      | Fence _ | Relay _ | Cell _ | Panel )
  | None ->
      near (State.place its) 45.

(* {1 On their own} *)

(* It does not fall on anybody, but for the one that is there to. *)
let slide_on (t : State.t) n (its : State.body) does part =
  let takes = Device.takes does in
  let sends, deadly =
    match (does : Device.t) with
    | Gate { sends; deadly; _ } -> (sends, deadly)
    | Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _ | Lock _
    | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _ | Relay _
    | Cell _ | Panel ->
        (None, false)
  in
  let open_ground t ~open_ =
    Option.fold part ~none:t ~some:(fun part -> Harm.open_part t part ~open_)
  in
  let under () = Option.fold part ~none:false ~some:(Harm.occupied t) in
  let at moves (its : State.body) =
    let walk =
      match (does : Device.t) with
      | Bridge { out; down; _ } ->
          let part = float_of_int moves /. float_of_int takes in
          let on a b = a +. ((b -. a) *. part) in
          Walk.standing
            { x = on out.x down.x; y = on out.y down.y; z = on out.z down.z }
            ~angle:(Walk.angle its.man.walk)
      | Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _ | Lock _
      | Gate _ | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _ | Relay _
      | Cell _ | Panel ->
          its.man.walk
    in
    { its with moves; man = { its.man with walk } }
  in
  if its.wants && not its.on then
    let moves = its.moves + 1 in
    if moves < takes then State.change t n (at moves)
    else
      let t = State.change t n (fun its -> { (at takes its) with on = true }) in
      let t = open_ground t ~open_:true in
      Option.fold sends ~none:t ~some:(State.send t)
  else if (not its.wants) && its.on then
    if (not deadly) && under () then t
    else
      let t = State.change t n (fun its -> { its with on = false }) in
      if deadly then t else open_ground t ~open_:false
  else if (not its.wants) && its.moves > 0 then
    let moves = its.moves - 1 in
    let t = State.change t n (at moves) in
    if moves = 0 && deadly then
      open_ground ~open_:false
        (Option.fold part ~none:t ~some:(fun part ->
             Harm.hit_there t part ~damage:200 Harm.Crushed))
    else t
  else t

(* A level crossing shuts while a train is on the strip across the line. *)
let mind_crossing (t : State.t) (its : State.body) barrier =
  let at = State.place its and angle = Walk.angle its.man.walk in
  let turn = angle *. Float.pi /. 180. in
  let on_it _ (body : State.body) =
    let named prefix = String.starts_with ~prefix body.man.name in
    (named "TREN" || named "VAGON")
    && State.there body
    &&
    let place = State.place body in
    let x = place.x -. at.x and y = place.y -. at.y in
    let along = Float.abs ((x *. cos turn) +. (y *. sin turn)) in
    let across = Float.abs ((y *. cos turn) -. (x *. sin turn)) in
    Float.min along across <= 60. && Float.max along across <= 410.
  in
  turn_named t barrier ~open_:(not (People.exists on_it t.bodies))

(* For how long one that rises by itself is left up. *)
let left_up = 30

let honked (t : State.t) at =
  List.exists
    (fun n ->
      match State.find t n with
      | Some vehicle -> State.distance (State.place vehicle) at <= 300.
      | None -> false)
    t.honks

let mind_itself (t : State.t) n (its : State.body) part =
  let under () = Option.fold part ~none:false ~some:(Harm.occupied t) in
  if honked t (State.place its) || (its.wants && under ()) then
    State.change t n (fun its -> { its with wants = true; busy_for = left_up })
  else if its.busy_for > 1 then
    State.change t n (fun its -> { its with busy_for = its.busy_for - 1 })
  else if its.wants then
    State.change t n (fun its -> { its with wants = false; busy_for = 0 })
  else t

(* Every second for as long as it rings. *)
let ring (t : State.t) n (its : State.body) =
  if its.rings <= 0 then t
  else
    let t =
      if its.rings mod 20 = 0 then
        let at = State.place its in
        State.noise ~danger:false (State.cue t "TELEFONO" at) ~by:n at 800.
      else t
    in
    State.change t n (fun its -> { its with rings = its.rings - 1 })

(* A mine, for who weighs as much as a man. *)
let trodden (t : State.t) n (its : State.body) =
  let at = State.place its in
  let treads _ (body : State.body) =
    (Harm.is_living body || Harm.is_vehicle body)
    && State.acts body && State.outside body && Option.is_none body.rides
    && State.distance at (State.place body) <= State.wide
    && Float.abs ((State.place body).z -. at.z) < 10.
  in
  if People.exists treads t.bodies then
    State.change t n (fun its -> { its with fuse = true })
  else t

(* It burns for as long as the mission lasts. *)
let blaze (t : State.t) n (its : State.body) part flames =
  match its.burns with
  | None -> State.change t n (fun its -> { its with moves = its.moves + 1 })
  | Some burnt ->
      let t =
        if burnt = 0 then Option.fold part ~none:t ~some:(Harm.spoil t) else t
      in
      let t =
        State.change t n (fun its -> { its with burns = Some (burnt + 1) })
      in
      if burnt mod 4 > 0 then t
      else
        let at = State.place its in
        {
          t with
          flames =
            List.map
              (fun (x, y) ->
                {
                  State.at = { at with x = at.x +. x; y = at.y +. y };
                  since = 0.;
                })
              flames
            @ t.flames;
        }

let on (t : State.t) n (its : State.body) =
  match (its.man.role, device its) with
  | _, None -> t
  | _, Some _ when not (State.there its) -> t
  | _, Some does -> (
      match does with
      | Barrier { part; automatic; _ } ->
          let t = if automatic then mind_itself t n its part else t in
          Option.fold (State.find t n) ~none:t ~some:(fun its ->
              slide_on t n its does part)
      | Gate { part; _ } | Lock { part; _ } | Bridge { part; _ } ->
          slide_on t n its does part
      | Crossing barrier -> mind_crossing t its barrier
      | Telephone _ -> ring t n its
      | Mine -> trodden t n its
      | Petrol { part; flames; _ } when its.on || Option.is_some its.burns ->
          blaze t n its part flames
      | Cell { gate; inside; _ } -> (
          match State.by_name t gate with
          | Some (_, gate) when gate.on || gate.gone ->
              free t (fun body ->
                  State.distance inside (State.place body) <= 300.)
          | Some _ | None -> t)
      | Ladder { hangs = false; _ } when its.on && its.moves < Device.takes does
        ->
          State.change t n (fun its -> { its with moves = its.moves + 1 })
      | Petrol _ | Switch _ | Works _ | Hollow _ | Fence _ | Ladder _ | Relay _
      | Panel ->
          t)

let told (t : State.t) event =
  People.fold
    (fun n body t ->
      let is = Option.equal String.equal (Some event) in
      match device body with
      | Some (Gate { opens; _ }) when is opens -> turn t n ~open_:true
      | Some (Gate { shuts; _ }) when is shuts -> turn t n ~open_:false
      | Some
          ( Gate _ | Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _
          | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _
          | Relay _ | Cell _ | Panel )
      | None ->
          t)
    t.bodies t

(* A vehicle that is driven against a barrier breaks it, and it is open for
   good. *)
let break_barrier (t : State.t) at ~reach =
  People.fold
    (fun n (its : State.body) t ->
      match device its with
      | Some (Barrier { part = Some (x, y); _ })
        when State.there its && (not its.on)
             && State.distance at { at with x; y } <= reach ->
          Harm.open_part
            (State.change (State.cue t "BOMBONA" at) n (fun its ->
                 { its with gone = true }))
            (x, y) ~open_:true
      | Some
          ( Barrier _ | Gate _ | Switch _ | Works _ | Telephone _ | Crossing _
          | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _
          | Relay _ | Cell _ | Panel )
      | None ->
          t)
    t.bodies t
