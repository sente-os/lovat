module People = State.People

(* The order is the original's: docs/rules.md. *)

let is_training number = number >= 21 && number <= 26

(* Each mission's own way off the map, once it is won: the event that sends the
   vehicle on it, and how long one sees it go. *)
let way_off = function
  | 2 -> Some ("DEMO", 300)
  | 3 -> Some ("HCAM", 100)
  | 4 -> Some ("DEMO", 200)
  | 6 -> Some ("DEMO", 200)
  | 7 | 8 -> Some ("DEMO", 150)
  | 9 -> Some ("DEMO", 70)
  | 10 -> Some ("DEMO", 180)
  | 12 | 13 -> Some ("DEMO", 100)
  | _ -> None

(* These wait until the explosions are over. *)
let waits_out number = number = 0 || number = 17
let all_dead = { State.outcome = Lost; why = "MUERTOS" }
let one_dead = { State.outcome = Lost; why = "MUERTO" }
let no_vehicle = { State.outcome = Lost; why = "VEHICULO" }
let left_behind = { State.outcome = Lost; why = "ATRAS" }
let won = { State.outcome = Won; why = "" }
let wait = 100

let at_point (t : State.t) point place =
  match point with
  | None -> true
  | Some (x, y) -> (
      match Ground.top_part t.ground ~x ~y with
      | Some part -> Ground.same_part t.ground part place
      | None -> false)

let leave (t : State.t) =
  match way_off t.mission.number with
  | None -> { t with verdict = Some won }
  | Some (event, ticks) ->
      let t = { t with leaving = Some 0 } in
      State.send (Rules.finish_with t ~after:ticks won) event

let judge (t : State.t) =
  let men =
    List.filter (fun (_, body) -> State.is_ours body) (People.bindings t.bodies)
  in
  let alive, dead = List.partition (fun (_, body) -> State.acts body) men in
  let free =
    List.filter (fun (_, (body : State.body)) -> not body.captive) alive
  in
  let done_ =
    List.for_all
      (Rules.goal_is t
         (if waits_out t.mission.number then Rules.has_gone else Rules.is_done))
      t.objectives
  in
  if is_training t.mission.number then
    match men with
    | (_, first) :: _
      when done_
           && (not (List.is_empty t.objectives))
           && State.acts first
           && Option.is_some t.mission.point
           && at_point t t.mission.point (State.place first) ->
        { t with verdict = Some won }
    | _ ->
        if List.is_empty free && not (List.is_empty men) then
          Rules.finish_with t ~after:wait all_dead
        else t
  else if List.is_empty free && not (List.is_empty men) then
    Rules.finish_with t ~after:wait all_dead
  else if not (List.is_empty dead) then { t with verdict = Some one_dead }
  else
    match t.mission.escape with
    | None ->
        if done_ && not (List.is_empty t.objectives) then
          { t with verdict = Some won }
        else t
    | Some { vehicle; point } -> (
        match State.by_name t vehicle with
        | None -> t
        | Some (_, its) when not (State.acts its) ->
            Rules.finish_with t ~after:wait no_vehicle
        | Some (number, its) ->
            let aboard (_, (body : State.body)) =
              Option.fold body.rides ~none:false ~some:(fun (its, _) ->
                  Int.equal its number)
            in
            if (not done_) || not (List.for_all aboard free) then t
            else if List.length free < List.length men then
              Rules.finish_with t left_behind
            else if at_point t point (State.place its) then leave t
            else t)

(* Once it is over it stays as it ended. *)
let on (t : State.t) =
  match (t.verdict, t.coming) with
  | Some _, _ -> t
  | None, Some (left, verdict) ->
      if left > 1 then { t with coming = Some (left - 1, verdict) }
      else { t with coming = None; verdict = Some verdict }
  | None, None -> judge t

(* {1 The mark} *)

let of_part value ~of_ ~limits:(three, two, one) =
  let value = float_of_int value and of_ = float_of_int of_ in
  if value < three *. of_ then 3
  else if value < two *. of_ then 2
  else if value < one *. of_ then 1
  else 0

let merit (t : State.t) =
  let men =
    People.fold
      (fun _ body count -> if State.is_ours body then count + 1 else count)
      t.bodies 0
  in
  let time = of_part t.clock ~of_:t.mission.par ~limits:(1.5, 2.5, 3.5) in
  let harm =
    of_part t.harmed ~of_:(200 * Int.max 1 men) ~limits:(0.25, 0.5, 0.75)
  in
  (time + harm) / 2
