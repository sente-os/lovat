module Place = Formats.Place

type stop = { at : Place.t; wait : float; angle : float option }
type ending = Round | Back | Stay

type route = {
  stops : stop array;
  ending : ending;
  speed : float;
  next : int;
  step : int;  (** 1 through the stops, -1 back *)
  waiting : float;
}

type t = {
  at : Place.t;
  angle : float;
  walked : float;
  route : route option;  (** [None] for good where one stands *)
}

let at t = t.at
let angle t = t.angle
let walked t = t.walked
let standing at ~angle = { at; angle; walked = 0.; route = None }

let at_speed speed t =
  { t with route = Option.map (fun route -> { route with speed }) t.route }

let moving t =
  match t.route with None -> false | Some route -> route.waiting <= 0.

let between (a : Place.t) (b : Place.t) = Float.hypot (b.x -. a.x) (b.y -. a.y)

let along stops ending ~speed ~from ~angle =
  (* One stop is no round: he goes there and stays. *)
  let ending =
    match (stops, ending) with
    | [ _ ], _ -> Stay
    | _, (Round | Back | Stay) -> ending
  in
  let still = standing from ~angle in
  (* Stops all in one place would be reached again and again in no time. *)
  let somewhere =
    match stops with
    | [] -> false
    | (first : stop) :: rest ->
        List.exists (fun (stop : stop) -> between first.at stop.at > 0.) rest
        || (match ending with Stay -> true | Round | Back -> false)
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
      }
    in
    { still with route = Some route }
  else still

let onwards route =
  let last = Array.length route.stops - 1 in
  let next = route.next + route.step in
  if next >= 0 && next <= last then Some { route with next }
  else
    match route.ending with
    | Round -> Some { route with next = 0 }
    | Back ->
        Some { route with next = route.next - route.step; step = -route.step }
    | Stay -> None

let facing (a : Place.t) (b : Place.t) =
  Float.atan2 (b.y -. a.y) (b.x -. a.x) *. 180. /. Float.pi

let rec after ticks t =
  match t.route with
  | None -> t
  | Some _ when ticks <= 0. -> t
  | Some route when route.waiting > 0. ->
      let stayed = Float.min ticks route.waiting in
      after (ticks -. stayed)
        { t with route = Some { route with waiting = route.waiting -. stayed } }
  | Some route ->
      let stop = route.stops.(route.next) in
      let left = between t.at stop.at in
      let step = route.speed *. ticks in
      let angle = if left > 0. then facing t.at stop.at else t.angle in
      if step < left then
        let part = step /. left in
        let towards a b = a +. ((b -. a) *. part) in
        let at =
          {
            Place.x = towards t.at.x stop.at.x;
            y = towards t.at.y stop.at.y;
            z = towards t.at.z stop.at.z;
          }
        in
        { t with at; angle; walked = t.walked +. step }
      else
        let onward =
          Option.map
            (fun route -> { route with waiting = stop.wait })
            (onwards route)
        in
        after
          (ticks -. (left /. route.speed))
          {
            at = stop.at;
            angle = Option.value stop.angle ~default:angle;
            walked = t.walked +. left;
            route = onward;
          }
