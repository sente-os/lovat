module Place = Formats.Place

(* The green beret alone climbs, and with nothing in his arms. *)
let climber (body : State.body) =
  String.equal body.man.name "COMANDO" && Option.is_none body.carries

(* Over walls, where there is no other way. *)
let legs_to (t : State.t) (body : State.body) places =
  let from = State.place body in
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

let walk (t : State.t) numbers ~run places =
  let men =
    List.filter_map
      (fun n -> Option.map (fun body -> (n, body)) (State.ours t n))
      numbers
  in
  let told =
    Order.go_together t.ground ~run places
      (List.map (fun (_, (body : State.body)) -> body.man) men)
  in
  List.fold_left2
    (fun t (n, _) (man : Mission.one) ->
      State.change t n (fun body ->
          (* With a load he never runs. *)
          let man =
            match (man.gait, body.carries) with
            | Running, Some _ ->
                { man with gait = Walking; walk = Walk.at_speed 2.5 man.walk }
            | (Running | Walking | Crawling), _ -> man
          in
          { body with man; errand = None; legs = legs_to t body places }))
    t men told

(* {2 Up a wall, and down} *)

let between (a : Place.t) (b : Place.t) part =
  let at a b = a +. ((b -. a) *. part) in
  { Place.x = at a.x b.x; y = at a.y b.y; z = at a.z b.z }

(* Where one is so many ticks after he began, or [None] once he is done. Up, he
   is slow until his head is 15 over the edge; down, he backs over it first. *)
let climbed ({ foot; top; up; gone } : State.climb) =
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
    let back = State.distance foot top in
    let down = gone -. back in
    let first = Float.min 15. high in
    if down < 0. then Some (between top { foot with z = top.z } (gone /. back))
    else if down < first /. 4. then at (high -. (4. *. down))
    else
      let left = high -. first -. (3. *. (down -. (first /. 4.))) in
      if left > 0. then at left else None

let climb_on (t : State.t) n (body : State.body) =
  match (body.climbs, body.legs) with
  | Some climb, _ -> (
      let angle = State.facing climb.foot climb.top in
      let gone = climb.gone +. 1. in
      let stand at (body : State.body) =
        { body with man = { body.man with walk = Walk.standing at ~angle } }
      in
      match climbed { climb with gone } with
      | Some at ->
          State.change t n (fun body ->
              { (stand at body) with climbs = Some { climb with gone } })
      | None ->
          State.change t n (fun body ->
              let at = if climb.up then climb.top else climb.foot in
              { (stand at body) with climbs = None; doing = None }))
  | None, _ :: _ when Walk.moving body.man.walk -> t
  | None, On_foot way :: legs ->
      State.change t n (fun body ->
          let stops =
            List.map (fun at -> { Walk.at; wait = 0.; angle = None }) way
          in
          let man = Order.stand_up body.man in
          let walk =
            Walk.along stops Stay ~speed:2.5 ~from:(State.place body)
              ~angle:(Walk.angle body.man.walk)
          in
          { body with legs; man = { man with walk; gait = Walking } })
  | None, Climb { foot; top; up } :: legs ->
      State.change (State.cue t "ESCALA" foot) n (fun body ->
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
