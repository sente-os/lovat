module Place = Formats.Place

type errand = Send of string | Board of string | Go_in of string

type stop = {
  at : Place.t;
  wait : float;
  angle : float option;
  speed : float option;
  does : errand list;
}

type ending = Round | Back | Stay | Again | Leave

type route = {
  stops : stop array;
  ending : ending;
  speed : float;
  next : int;
  step : int;  (** 1 through the stops, -1 back *)
  waiting : float;
  starts_over : bool;  (** at its first stop, without going there *)
}

type t = {
  at : Place.t;
  angle : float;
  walked : float;
  lead : Place.t list;  (** to where the route begins *)
  route : route option;  (** [None] for good where one stands *)
  asks : errand list;
  left : bool;
}

let stop at = { at; wait = 0.; angle = None; speed = None; does = [] }
let at t = t.at
let angle t = t.angle
let walked t = t.walked
let asks t = t.asks
let answered t = { t with asks = [] }
let left t = t.left

let standing at ~angle =
  { at; angle; walked = 0.; lead = []; route = None; asks = []; left = false }

let at_speed speed t =
  { t with route = Option.map (fun route -> { route with speed }) t.route }

let moving t =
  match t.route with
  | None -> false
  | Some route -> List.is_empty t.asks && route.waiting <= 0.

let on_its_way t = Option.is_some t.route || not (List.is_empty t.asks)
let between (a : Place.t) (b : Place.t) = Float.hypot (b.x -. a.x) (b.y -. a.y)

let along ?(lead = []) stops ending ~speed ~from ~angle =
  (* One stop is no round: he goes there and stays. *)
  let ending =
    match (stops, ending) with
    | [ _ ], (Round | Back | Again) -> Stay
    | _, (Round | Back | Stay | Again | Leave) -> ending
  in
  let still = standing from ~angle in
  (* Stops all in one place would be reached again and again in no time. *)
  let somewhere =
    match stops with
    | [] -> false
    | (first : stop) :: rest ->
        List.exists (fun (stop : stop) -> between first.at stop.at > 0.) rest
        || List.exists (fun stop -> not (List.is_empty stop.does)) stops
        || (match ending with
             | Stay | Leave -> true
             | Round | Back | Again -> false)
           && between from first.at > 0.
  in
  if somewhere && speed > 0. then
    let route =
      {
        stops = Array.of_list stops;
        ending;
        speed;
        next = 0;
        step = 1;
        waiting = 0.;
        starts_over = false;
      }
    in
    { still with lead; route = Some route }
  else
    match stops with
    | [ { angle = Some angle; at; _ } ] when between from at <= 0. ->
        { still with angle }
    | _ -> still

let onwards route =
  let last = Array.length route.stops - 1 in
  let next = route.next + route.step in
  if next >= 0 && next <= last then Some { route with next }
  else
    match route.ending with
    | Round -> Some { route with next = 0 }
    | Back ->
        Some { route with next = route.next - route.step; step = -route.step }
    | Again -> Some { route with next = 0; starts_over = true }
    | Stay | Leave -> None

let facing (a : Place.t) (b : Place.t) =
  Float.atan2 (b.y -. a.y) (b.x -. a.x) *. 180. /. Float.pi

let speed_of route =
  match route.stops.(route.next).speed with
  | Some speed when speed > 0. -> speed
  | Some _ | None -> route.speed

let heading t =
  match (t.route, t.lead) with
  | Some route, _ when route.waiting > 0. || route.starts_over -> None
  | Some route, at :: _ -> Some (at, speed_of route)
  | Some route, [] -> Some (route.stops.(route.next).at, speed_of route)
  | None, _ -> None

let arrived t =
  match (t.route, t.lead) with
  | None, _ -> t
  | Some _, _ :: lead -> { t with lead }
  | Some route, [] ->
      let stop = route.stops.(route.next) in
      let onward =
        Option.map
          (fun route -> { route with waiting = stop.wait })
          (onwards route)
      in
      let leaves =
        match route.ending with
        | Leave -> Option.is_none onward
        | Round | Back | Stay | Again -> false
      in
      { t with route = onward; asks = stop.does; left = leaves }

let detour places t =
  match t.route with
  | None -> t
  | Some route ->
      {
        t with
        lead = places @ t.lead;
        route = Some { route with waiting = 0. };
      }

let moved_to at ~angle t =
  { t with at; angle; walked = t.walked +. between t.at at }

let rec after ticks t =
  match t.route with
  | None -> t
  | Some _ when ticks <= 0. || not (List.is_empty t.asks) -> t
  | Some route when route.waiting > 0. ->
      let stayed = Float.min ticks route.waiting in
      after (ticks -. stayed)
        { t with route = Some { route with waiting = route.waiting -. stayed } }
  | Some route when route.starts_over ->
      let first = route.stops.(0) in
      let next = Int.min 1 (Array.length route.stops - 1) in
      after ticks
        {
          t with
          at = first.at;
          angle = Option.value first.angle ~default:t.angle;
          route = Some { route with next; starts_over = false };
        }
  | Some route ->
      let goal, faces =
        match t.lead with
        | at :: _ -> (at, None)
        | [] ->
            let stop = route.stops.(route.next) in
            (stop.at, stop.angle)
      in
      let left = between t.at goal in
      let speed = speed_of route in
      let step = speed *. ticks in
      let angle = if left > 0. then facing t.at goal else t.angle in
      if step < left then
        let part = step /. left in
        let towards a b = a +. ((b -. a) *. part) in
        let at =
          {
            Place.x = towards t.at.x goal.x;
            y = towards t.at.y goal.y;
            z = towards t.at.z goal.z;
          }
        in
        { t with at; angle; walked = t.walked +. step }
      else
        after
          (ticks -. (left /. speed))
          (arrived
             {
               t with
               at = goal;
               angle = Option.value faces ~default:angle;
               walked = t.walked +. left;
             })

(* {1 In a kept game} *)

let errand_form =
  {
    Form.write =
      (fun errand ->
        let name, what =
          match errand with
          | Send event -> ("send", event)
          | Board vehicle -> ("board", vehicle)
          | Go_in house -> ("go-in", house)
        in
        Form.List [ Word name; Word what ]);
    read =
      (function
      | List [ Word "send"; Word event ] -> Some (Send event)
      | List [ Word "board"; Word vehicle ] -> Some (Board vehicle)
      | List [ Word "go-in"; Word house ] -> Some (Go_in house)
      | List _ | Word _ -> None);
  }

let nowhere = { Place.x = 0.; y = 0.; z = 0. }

let stop_form =
  let part = Form.part in
  Form.whole ~usual:(stop nowhere)
    [
      part "at" Form.place
        (fun (stop : stop) -> stop.at)
        (fun at (stop : stop) -> { stop with at });
      part "wait" Form.float
        (fun stop -> stop.wait)
        (fun wait stop -> { stop with wait });
      part "angle" (Form.option Form.float)
        (fun (stop : stop) -> stop.angle)
        (fun angle (stop : stop) -> { stop with angle });
      part "speed" (Form.option Form.float)
        (fun (stop : stop) -> stop.speed)
        (fun speed (stop : stop) -> { stop with speed });
      part "does" (Form.list errand_form)
        (fun stop -> stop.does)
        (fun does stop -> { stop with does });
    ]

let ending_form =
  {
    Form.write =
      (fun ending ->
        Form.Word
          (match ending with
          | Round -> "round"
          | Back -> "back"
          | Stay -> "stay"
          | Again -> "again"
          | Leave -> "leave"));
    read =
      (function
      | Word "round" -> Some Round
      | Word "back" -> Some Back
      | Word "stay" -> Some Stay
      | Word "again" -> Some Again
      | Word "leave" -> Some Leave
      | Word _ | List _ -> None);
  }

let route_form =
  let usual =
    {
      stops = [||];
      ending = Stay;
      speed = 1.;
      next = 0;
      step = 1;
      waiting = 0.;
      starts_over = false;
    }
  in
  let part = Form.part in
  let form =
    Form.whole ~usual
      [
        part "stops"
          (Form.map Array.of_list Array.to_list (Form.list stop_form))
          (fun route -> route.stops)
          (fun stops route -> { route with stops });
        part "ending" ending_form
          (fun route -> route.ending)
          (fun ending route -> { route with ending });
        part "speed" Form.float
          (fun (route : route) -> route.speed)
          (fun speed (route : route) -> { route with speed });
        part "next" Form.int
          (fun route -> route.next)
          (fun next route -> { route with next });
        part "step" Form.int
          (fun route -> route.step)
          (fun step route -> { route with step });
        part "waiting" Form.float
          (fun route -> route.waiting)
          (fun waiting route -> { route with waiting });
        part "starts-over" Form.bool
          (fun route -> route.starts_over)
          (fun starts_over route -> { route with starts_over });
      ]
  in
  let can_be_walked route =
    route.next >= 0
    && route.next < Array.length route.stops
    && Int.abs route.step = 1
    && route.speed > 0.
  in
  {
    form with
    read =
      (fun value ->
        match form.read value with
        | Some route when can_be_walked route -> Some route
        | Some _ | None -> None);
  }

let form =
  let part = Form.part in
  Form.whole
    ~usual:(standing nowhere ~angle:0.)
    [
      part "at" Form.place (fun t -> t.at) (fun at t -> { t with at });
      part "angle" Form.float
        (fun t -> t.angle)
        (fun angle t -> { t with angle });
      part "walked" Form.float
        (fun t -> t.walked)
        (fun walked t -> { t with walked });
      part "lead" (Form.list Form.place)
        (fun t -> t.lead)
        (fun lead t -> { t with lead });
      part "route" (Form.option route_form)
        (fun t -> t.route)
        (fun route t -> { t with route });
      part "asks" (Form.list errand_form)
        (fun t -> t.asks)
        (fun asks t -> { t with asks });
      part "left" Form.bool (fun t -> t.left) (fun left t -> { t with left });
    ]
