module People = State.People

let walks (t : State.t) n at ~gait =
  let speed =
    match gait with Mission.Running -> 3. | Walking | Crawling -> 2.
  in
  State.change t n (fun body -> Errands.gone_to t body speed at ~gait)

let near (body : State.body) at far =
  State.distance (State.place body) at <= far

let step (t : State.t) n temper =
  State.change t n (fun body -> { body with temper; busy_for = 0 })

let wait (t : State.t) n =
  State.change t n (fun body -> { body with busy_for = body.busy_for + 1 })

let back_to_round (t : State.t) n =
  State.change t n (fun body ->
      match body.round with
      | None -> { body with temper = 0; busy_for = 0 }
      | Some round ->
          {
            body with
            round = None;
            bound = None;
            blocked = false;
            temper = 0;
            busy_for = 0;
            man = { body.man with walk = round; gait = Walking };
          })

(* Goes back to where he left his round, and on with it. *)
let return (t : State.t) n (body : State.body) =
  match body.round with
  | Some round when not (near body (Walk.at round) 12. || body.blocked) ->
      walks t n (Walk.at round) ~gait:Walking
  | Some _ | None -> back_to_round t n

(* {1 An engineer} *)

(* Alarmed, he tells the others, runs to his switch, and throws it. Steps: 0 at
   his post, 1 on the way, 2 at it, 3 on the way back. *)
let engineer (t : State.t) noises sees n (body : State.body) ~spot ~switch
    ~calls =
  match body.temper with
  | 0 ->
      let at = State.place body in
      let hears (noise : State.noise) =
        noise.danger && State.distance noise.place at <= noise.radius
      in
      if List.exists hears noises || sees body then
        State.send (step t n 1) calls
      else t
  | 1 ->
      let t = State.change t n Errands.leave_round in
      if near body spot 12. then
        State.change (step t n 2) n (fun body ->
            State.play "PONEBOMBA" 14. (State.still body))
      else walks t n spot ~gait:Running
  | 2 when body.busy_for >= 12 ->
      let t =
        match State.by_name t switch with
        | Some (on, its) when not its.on -> Machines.throw_switch t on its
        | Some _ | None -> t
      in
      step t n 3
  | 2 -> wait t n
  | _ -> return t n body

(* {1 Who keeps a barrier} *)

(* Steps: 0 at his post, 1 to its control, 2 while it is up, 3 back. *)
let keep_up (t : State.t) n (body : State.body) ~barriers ~control =
  let named name = State.by_name t name in
  let its =
    match control with
    | Some control -> Option.to_list (named control)
    | None -> List.filter_map named barriers
  in
  let turn (t : State.t) ~open_ =
    List.fold_left
      (fun t (_, (its : State.body)) ->
        Machines.turn_named t its.man.name ~open_)
      t its
  in
  let spot =
    List.find_map
      (fun (_, its) ->
        match Machines.device its with
        | Some (Barrier { control = Some control; _ }) -> Some control
        | Some
            ( Barrier _ | Switch _ | Works _ | Telephone _ | Crossing _ | Gate _
            | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _
            | Ladder _ | Relay _ | Cell _ | Panel )
        | None ->
            List.find_opt
              (fun at -> Option.is_some (Ground.stands t.ground at ~step:35.))
              (Machines.places t its))
      its
  in
  let up = List.exists (fun (_, (its : State.body)) -> its.wants) its in
  let busy =
    List.exists
      (fun (_, (its : State.body)) ->
        Option.fold
          (Option.bind (Machines.device its) Device.part_of)
          ~none:false ~some:(Harm.occupied t))
      its
  in
  let honked =
    List.exists (fun (_, its) -> Machines.honked t (State.place its)) its
  in
  match (body.temper, spot) with
  | _, None -> t
  | 0, Some _ -> if honked || (up && t.clock mod 100 = 0) then step t n 1 else t
  | 1, Some spot ->
      let t = State.change t n Errands.leave_round in
      if near body spot 14. then
        step (turn (State.change t n State.still) ~open_:(not up)) n 2
      else walks t n spot ~gait:Walking
  | 2, Some _ ->
      if busy || honked then
        State.change t n (fun body -> { body with busy_for = 0 })
      else if body.busy_for >= 45 then step (turn t ~open_:false) n 3
      else wait t n
  | _, Some _ -> return t n body

(* At his post there is next to nothing to ask. *)
let keeper (t : State.t) n (body : State.body) ~barriers ~control =
  if body.temper = 0 && List.is_empty t.honks && t.clock mod 100 > 0 then t
  else keep_up t n body ~barriers ~control

(* {1 Who answers a telephone} *)

(* Steps: 0 at his post, 1 to it, 2 by it, 3 back. *)
let answers (t : State.t) n (body : State.body) ~waits =
  let ringing =
    People.fold
      (fun _ (its : State.body) found ->
        match (found, Machines.device its) with
        | None, Some (Telephone _)
          when its.rings > 0 && near body (State.place its) 800. ->
            Some its
        | ( (Some _ | None),
            ( Some
                ( Telephone _ | Barrier _ | Switch _ | Works _ | Crossing _
                | Gate _ | Lock _ | Bridge _ | Petrol _ | Hollow _ | Mine
                | Fence _ | Ladder _ | Relay _ | Cell _ | Panel )
            | None ) ) ->
            found)
      t.bodies None
  in
  match (body.temper, ringing) with
  | 0, None -> t
  | 0, Some _ -> step t n 1
  | 1, Some its -> (
      let t = State.change t n Errands.leave_round in
      let places =
        List.find_opt
          (fun at -> Option.is_some (Ground.stands t.ground at ~step:35.))
          (Machines.places t its)
      in
      match places with
      | Some spot when not (near body spot 12.) -> walks t n spot ~gait:Walking
      | Some _ | None -> step (State.change t n State.still) n 2)
  | 1, None -> step t n 3
  | 2, Some _ -> State.change t n (fun body -> { body with busy_for = 0 })
  | 2, None -> if body.busy_for >= waits then step t n 3 else wait t n
  | _, _ -> return t n body

(* {1 Who follows another} *)

let follow (t : State.t) n (body : State.body) ~whom ~behind ~slack =
  match State.by_name t whom with
  | Some (_, its) when State.acts its && not (body.captive || its.captive) -> (
      match (its.rides, body.rides) with
      | Some (vehicle, _), None -> (
          match State.find t vehicle with
          | Some ({ man = { role = Vehicle kind; _ }; _ } as wheels) ->
              let at = State.place wheels in
              let angle = Walk.angle wheels.man.walk in
              if
                State.off_side kind ~at ~angle (State.place body)
                <= (2. *. State.wide) +. 5.
              then Vehicles.board t n ~vehicle
              else
                let side =
                  List.find_map
                    (fun side ->
                      Ground.stands t.ground ~step:35.
                        (State.at_side kind ~at ~angle ~towards:(angle +. side)))
                    [ 180.; 90.; 270.; 0. ]
                in
                Option.fold side ~none:t ~some:(fun at ->
                    walks t n at ~gait:Running)
          | Some _ | None -> t)
      | None, Some _ ->
          Option.value ~default:t
            (Vehicles.get_out t n ~towards:[ State.place its ])
      | Some _, Some _ -> t
      | None, None ->
          let far = State.distance (State.place body) (State.place its) in
          if far > behind +. slack then
            walks t n (State.place its) ~gait:Running
          else if far > behind +. 10. then
            walks t n (State.place its) ~gait:its.man.gait
          else if Walk.moving body.man.walk then
            State.change t n (fun body ->
                { (State.still body) with bound = None })
          else t)
  | Some _ | None -> t

let on noises sees (t : State.t) n (body : State.body) =
  let calm =
    Option.fold body.mind ~none:true ~some:Mind.calm
    && Option.is_none body.listens
    && Option.is_none body.indoors
  in
  match body.man.job with
  | Some (Engineer { spot; switch; calls; off = _ }) ->
      engineer t noises sees n body ~spot ~switch ~calls
  | Some (Keeper { barriers; control }) when calm ->
      keeper t n body ~barriers ~control
  | Some (Answers_telephone { waits }) when calm -> answers t n body ~waits
  | Some (Follows { whom; behind; slack }) ->
      follow t n body ~whom ~behind ~slack
  | Some (Keeper _ | Answers_telephone _ | Listens _ | Crew) | None -> t

(* The others are told by one of them, and sent back once it is done. *)
let told (t : State.t) event =
  People.fold
    (fun n (body : State.body) t ->
      match body.man.job with
      | Some (Engineer { calls; off; _ }) when State.acts body ->
          if body.temper = 0 && String.equal event calls then step t n 1
          else if body.temper = 1 && Option.equal String.equal off (Some event)
          then step t n 3
          else t
      | Some
          ( Engineer _ | Keeper _ | Answers_telephone _ | Follows _ | Listens _
          | Crew )
      | None ->
          t)
    t.bodies t
