module Place = Formats.Place

(* Guesses, to be checked against the original: the legs take as long over a
   stride at any of them, as its pictures show, 33 of the ground walking and 75
   running; a crawl is slower than that would make it. *)
let speed = function
  | Mission.Walking -> 2.
  | Running -> 2. *. 75. /. 33.
  | Crawling -> 1.

let go ground ~run places (one : Mission.one) =
  let from = Walk.at one.walk in
  match List.find_map (fun place -> Ground.way ground ~from place) places with
  | None -> one
  | Some way ->
      let gait =
        match one.gait with
        | Crawling -> Mission.Crawling
        | Walking | Running -> if run then Running else Walking
      in
      let stops =
        List.map (fun at -> { Walk.at; wait = 0.; angle = None }) way
      in
      let walk =
        Walk.along stops Stay ~speed:(speed gait) ~from
          ~angle:(Walk.angle one.walk)
      in
      { one with gait; walk }

(* A guess, to be checked against the original: in a ring, a man's width
   between them. *)
let ring = 22.

let go_together ground ~run places ones =
  match ones with
  | [] | [ _ ] -> List.map (go ground ~run places) ones
  | _ :: _ :: _ ->
      let count = float_of_int (List.length ones) in
      List.mapi
        (fun n one ->
          let turn = 2. *. Float.pi *. float_of_int n /. count in
          let own (place : Place.t) =
            {
              place with
              x = place.x +. (ring *. cos turn);
              y = place.y +. (ring *. sin turn);
            }
          in
          (* His own spot may be in a wall. *)
          go ground ~run
            (List.concat_map (fun place -> [ own place; place ]) places)
            one)
        ones

let with_gait gait (one : Mission.one) =
  { one with gait; walk = Walk.at_speed (speed gait) one.walk }

let lie_down one = with_gait Crawling one

let stand_up (one : Mission.one) =
  match one.gait with
  | Crawling -> with_gait Walking one
  | Walking | Running -> one
