module People = State.People

(* {1 Routes} *)

(* From where he is, round what is in the way, to where the route begins. Who
   drives takes his vehicle there by itself. *)
let take (t : State.t) n (route : Route.t) =
  State.change t n (fun body ->
      let from = State.place body and angle = Walk.angle body.man.walk in
      let on_wheels = Option.is_some body.rides || Harm.is_vehicle body in
      if on_wheels then
        {
          body with
          way = route.called;
          drives = Some (Route.follow route ~from ~angle);
        }
      else
        let lead =
          match route.stops with
          | first :: _ -> Ground.way t.ground ~from first.at
          | [] -> None
        in
        let walk = Route.follow ?lead route ~from ~angle in
        let body = { body with way = route.called } in
        (* One who is after somebody goes on with it first. *)
        if Option.is_some body.round then { body with round = Some walk }
        else { body with man = { body.man with walk; gait = Walking } })

let way_called (body : State.body) event =
  List.find_opt
    (fun (way : Route.t) -> String.equal way.called event)
    body.man.duty.ways

let finished (body : State.body) =
  let walk =
    match (body.drives, body.round) with
    | Some walk, _ | None, Some walk -> walk
    | None, None -> body.man.walk
  in
  not (Walk.on_its_way walk)

let patrol_of (body : State.body) =
  match body.man.role with
  | Mission.Soldier { patrol; _ } -> patrol
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      None

(* One comes out of a house each second. *)
let between_men = 20

let home_of (t : State.t) (body : State.body) =
  Option.bind body.man.duty.inside (fun name ->
      List.find_opt
        (fun (_, (its : State.body)) ->
          String.equal its.man.name name && State.there its)
        (People.bindings t.bodies))

let same_patrol id (body : State.body) =
  Option.equal String.equal (patrol_of body) (Some id)

(* A patrol that is all dead is made again from the soldiers its house has in
   reserve, all but one of them. *)
let remake (t : State.t) =
  let patrols =
    List.sort_uniq String.compare
      (List.filter_map
         (fun (_, (body : State.body)) ->
           if body.man.duty.remade then patrol_of body else None)
         (People.bindings t.bodies))
  in
  List.fold_left
    (fun (t : State.t) id ->
      let all =
        List.filter
          (fun (_, body) -> same_patrol id body)
          (People.bindings t.bodies)
      in
      let dead = List.for_all (fun (_, body) -> not (State.acts body)) all in
      let home =
        List.find_map (fun (_, (body : State.body)) -> home_of t body) all
      in
      match home with
      | Some (house, its) when dead && its.reserve > 1 ->
          (* As many as its column is long: each place once. *)
          let first =
            List.sort_uniq
              (fun (_, (a : State.body)) (_, (b : State.body)) ->
                Int.compare a.man.duty.column b.man.duty.column)
              all
          in
          let men = List.filteri (fun n _ -> n < its.reserve - 1) first in
          let next =
            match People.max_binding_opt t.bodies with
            | Some (last, _) -> last + 1
            | None -> 0
          in
          let at =
            Walk.standing (State.place its) ~angle:(Walk.angle its.man.walk)
          in
          let bodies, _ =
            List.fold_left
              (fun (bodies, number) (like, (old : State.body)) ->
                let body =
                  State.body_of { old.man with walk = at; gait = Walking }
                in
                ( People.add number
                    {
                      body with
                      like = Some (Option.value old.like ~default:like);
                      indoors = Some { house; spent = 0; out = None };
                    }
                    bodies,
                  number + 1 ))
              (t.bodies, next) men
          in
          State.change { t with bodies } house (fun its ->
              { its with reserve = its.reserve - List.length men })
      | Some _ | None -> t)
    t patrols

(* {1 Events} *)

let wakes (body : State.body) event =
  let waits = Option.is_some body.indoors && Option.is_none body.calls in
  let patrol = Option.is_some (patrol_of body) in
  State.acts body && waits && Option.is_none body.round
  && (List.exists (String.equal event) body.man.duty.wakes
     || ((not patrol) && Option.is_some (way_called body event)))

let first_way (body : State.body) event =
  match (way_called body event, body.man.duty.ways) with
  | Some way, _ -> Some way
  | None, way :: _ -> Some way
  | None, [] -> None

let hear (t : State.t) event n (body : State.body) =
  if not (State.acts body) then t
  else if wakes body event then
    State.change t n (fun body ->
        {
          body with
          calls =
            Some ((between_men * body.man.duty.column) + 1, first_way body event);
        })
  else if Option.is_some body.indoors then t
  else
    match way_called body event with
    | Some way when (not (String.equal body.way event)) || finished body ->
        take t n way
    | Some _ | None -> t

(* Those whom an event is for: one alone, or all who wait for it. *)
let deliver (t : State.t) event to_ =
  match to_ with
  | Some n -> Option.fold (State.find t n) ~none:t ~some:(hear t event n)
  | None ->
      let woken =
        People.exists
          (fun _ (body : State.body) ->
            body.man.duty.remade
            && List.exists (String.equal event) body.man.duty.wakes)
          t.bodies
      in
      let t = if woken then remake t else t in
      let t = Machines.told t event in
      People.fold (fun n body t -> hear t event n body) t.bodies t

(* {1 What one does at a stop of his route} *)

let the_walk (body : State.body) =
  match (body.drives, body.round) with
  | Some walk, _ -> Some walk
  | None, Some _ -> None
  | None, None -> Some body.man.walk

let with_walk (body : State.body) walk =
  match body.drives with
  | Some _ -> { body with drives = Some walk }
  | None -> { body with man = { body.man with walk } }

let get_off (t : State.t) n (body : State.body) vehicle walk =
  let spot =
    match State.find t vehicle with
    | Some ({ man = { role = Vehicle its_kind; _ }; _ } as its) ->
        let at = State.place its and angle = Walk.angle its.man.walk in
        List.find_map
          (fun side ->
            Ground.stands t.ground ~step:35.
              (State.at_side its_kind ~at ~angle ~towards:(angle +. side)))
          [ 90.; -90.; 180.; 0. ]
    | Some _ | None -> None
  in
  let at = Option.value spot ~default:(State.place body) in
  State.change t n (fun body ->
      {
        body with
        rides = None;
        drives = None;
        before = at;
        man =
          {
            body.man with
            walk = Walk.moved_to at ~angle:(Walk.angle walk) walk;
          };
      })

let get_on (t : State.t) n name walk =
  match State.by_name t name with
  | Some (vehicle, its) when State.acts its ->
      State.change t n (fun body ->
          {
            body with
            rides = Some (vehicle, 0);
            drives = Some walk;
            man = { body.man with gait = Walking };
          })
  | Some _ | None -> t

let go_inside (t : State.t) n name walk =
  match State.by_name t name with
  | Some (house, its) when State.there its ->
      State.change t n (fun body ->
          {
            body with
            indoors = Some { house; spent = 0; out = None };
            man =
              {
                body.man with
                walk =
                  Walk.moved_to (State.place its) ~angle:(Walk.angle walk) walk;
              };
          })
  | Some _ | None -> t

(* What is asked on a vehicle's route of one who can walk is for who drives it:
   he takes the rest of the route over. *)
let hand_over (t : State.t) n walk =
  let drives (body : State.body) =
    match body.rides with
    | Some (its, 0) -> Int.equal its n
    | Some (_, _) | None -> false
  in
  match
    List.find_opt (fun (_, body) -> drives body) (People.bindings t.bodies)
  with
  | None -> None
  | Some (driver, _) ->
      let t = State.change t n (fun body -> { body with drives = None }) in
      Some
        (State.change t driver (fun body -> { body with drives = Some walk }))

let for_a_man (ask : Walk.errand) =
  match ask with Board _ | Go_in _ -> true | Send _ -> false

let asked (t : State.t) n (body : State.body) =
  match the_walk body with
  | None -> t
  | Some walk
    when Harm.is_vehicle body && List.exists for_a_man (Walk.asks walk) ->
      Option.value (hand_over t n walk)
        ~default:
          (State.change t n (fun body -> with_walk body (Walk.answered walk)))
  | Some walk when List.is_empty (Walk.asks walk) ->
      if Walk.left walk then
        (* With all that are in it. *)
        {
          t with
          bodies =
            People.mapi
              (fun other (body : State.body) ->
                let rides_it =
                  Option.fold body.rides ~none:false ~some:(fun (its, _) ->
                      its = n
                      || Option.equal Int.equal (Some its)
                           (Option.map fst
                              (Option.bind (State.find t n) (fun body ->
                                   body.rides))))
                in
                let is_it =
                  other = n
                  || Option.fold (State.find t n) ~none:false
                       ~some:(fun (body : State.body) ->
                         Option.equal Int.equal (Some other)
                           (Option.map fst body.rides))
                in
                if rides_it || is_it then { body with gone = true } else body)
              t.bodies;
        }
      else t
  | Some walk ->
      let asks = Walk.asks walk in
      let walk = Walk.answered walk in
      let t = State.change t n (fun body -> with_walk body walk) in
      List.fold_left
        (fun t ask ->
          match (State.find t n, (ask : Walk.errand)) with
          | None, _ -> t
          | Some _, Send event -> State.send t event
          | Some body, Board name -> (
              match body.rides with
              | Some (vehicle, _) -> get_off t n body vehicle walk
              | None -> get_on t n name walk)
          | Some { rides = Some (vehicle, _); _ }, Go_in name ->
              go_inside (get_off t n body vehicle walk) n name walk
          | Some { rides = None; _ }, Go_in name -> go_inside t n name walk)
        t asks

(* {1 Out of a house} *)

let out_now (t : State.t) n (stay : State.stay) =
  State.change t n (fun body ->
      {
        body with
        indoors =
          Some
            {
              stay with
              out = Some { places = []; run = false; told = t.clock + n };
            };
      })

(* He comes out when he is called, or when his route goes on from there. *)
let out_of_doors (t : State.t) n (body : State.body) =
  match (body.calls, body.indoors) with
  | Some (left, way), Some _ when left > 1 ->
      State.change t n (fun body -> { body with calls = Some (left - 1, way) })
  | Some (_, way), Some ({ out = None; _ } as stay) ->
      State.change (out_now t n stay) n (fun body ->
          { body with calls = Some (0, way) })
  | Some _, Some { out = Some _; _ } -> t
  | Some (_, way), None ->
      let t = State.change t n (fun body -> { body with calls = None }) in
      Option.fold way ~none:t ~some:(take t n)
  | None, Some ({ out = None; _ } as stay)
    when State.is_soldier body && Walk.moving body.man.walk ->
      out_now t n stay
  | None, (Some _ | None) -> t

(* {1 Alarms and lines} *)

let alarms (t : State.t) (noises : State.noise list) =
  List.fold_left
    (fun (t : State.t) (alarm : Mission.alarm) ->
      let raises (noise : State.noise) =
        (if alarm.blasts then noise.blast else noise.danger)
        && Ground.within t.ground alarm.zone noise.place
      in
      match List.find_opt raises noises with
      | None -> t
      | Some noise ->
          let t = State.send t alarm.event in
          if Option.is_some t.siren then t
          else State.cue { t with siren = Some 0 } "SIRENA" noise.place)
    t t.mission.alarms

(* A house that listens. *)
let listeners (t : State.t) (noises : State.noise list) =
  People.fold
    (fun _ (body : State.body) t ->
      match body.man.job with
      | Some (Listens event)
        when State.there body
             && List.exists
                  (fun (noise : State.noise) ->
                    noise.danger
                    && State.distance noise.place (State.place body)
                       <= noise.radius)
                  noises ->
          State.send t event
      | Some
          ( Listens _ | Engineer _ | Keeper _ | Answers_telephone _ | Follows _
          | Crew )
      | None ->
          t)
    t.bodies t

let trips (t : State.t) n (body : State.body) =
  if
    (not (State.acts body))
    || (not (State.outside body))
    || not (Harm.is_living body || Harm.is_vehicle body)
  then t
  else
    let to_ = State.place body in
    if State.distance body.before to_ <= 0. then t
    else
      List.fold_left
        (fun (t : State.t) (trip : State.trip) ->
          let line = trip.line in
          let for_him =
            List.is_empty line.whom
            || List.exists (String.equal body.man.name) line.whom
          in
          match trip.ends with
          | Some ends
            when trip.armed && for_him && Option.is_none body.rides
                 && Ground.crosses ends ~from:body.before to_ ->
              if line.its_own then State.send ~to_:n t line.event
              else State.send t line.event
          | Some _ | None -> t)
        t t.trips
