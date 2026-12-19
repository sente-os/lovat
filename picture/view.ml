type t = {
  map : int * int;
  room : int * int;
  scale : float;
  x : float;  (** what is at the left, on the map *)
  y : float;
}

let largest = 3.4
let scale t = t.scale

let check (width, height) =
  if width <= 0 || height <= 0 then invalid_arg "View: an empty side"

(* How much of the map the room has place for, along one side. *)
let length t side = float_of_int (side t.room) /. t.scale
let within ~high n = Float.max 0. (Float.min high n)

let from t (x, y) =
  let furthest side = float_of_int (side t.map) -. length t side in
  {
    t with
    x = within ~high:(furthest fst) x;
    y = within ~high:(furthest snd) y;
  }

let make ~map ~room =
  check map;
  check room;
  { map; room; scale = 1.; x = 0.; y = 0. }

let exact_middle t =
  let along side at =
    at +. (Float.min (float_of_int (side t.map)) (length t side) /. 2.)
  in
  (along fst t.x, along snd t.y)

let around t (x, y) =
  from t (x -. (length t fst /. 2.), y -. (length t snd /. 2.))

let smallest t =
  let fills side = float_of_int (side t.room) /. float_of_int (side t.map) in
  Float.min 1. (Float.max (fills fst) (fills snd))

let scaled t scale =
  let scale = Float.max (smallest t) (Float.min largest scale) in
  around { t with scale } (exact_middle t)

let in_room t room =
  check room;
  let middle = exact_middle t in
  let t = { t with room } in
  around { t with scale = Float.max (smallest t) t.scale } middle

let look_at t (x, y) = around t (float_of_int x, float_of_int y)

let move t ~across ~down =
  from t (t.x +. (across /. t.scale), t.y +. (down /. t.scale))

let along t part =
  let furthest side = part *. (float_of_int (side t.map) -. length t side) in
  from t (furthest fst, furthest snd)

let middle t =
  let x, y = exact_middle t in
  (Float.to_int x, Float.to_int y)

let shown t =
  let along side =
    Int.min (side t.room)
      (Float.to_int (Float.round (float_of_int (side t.map) *. t.scale)))
  in
  (along fst, along snd)

(* One more than the last pixel is from the first, so that its width stays the
   same while the view moves. *)
let seen t =
  let wide, high = shown t in
  let along side from shown =
    let needed =
      Float.to_int (Float.ceil (float_of_int (shown - 1) /. t.scale)) + 1
    in
    let length = Int.min (side t.map) needed in
    (Int.min (Float.to_int from) (side t.map - length), length)
  in
  let left, width = along fst t.x wide in
  let top, height = along snd t.y high in
  (left, top, width, height)

let place t from n =
  Float.to_int (Float.floor (from +. (float_of_int n /. t.scale)))

let on_map t (x, y) = (place t t.x x, place t t.y y)

let on_screen t (x, y) =
  let along from at =
    Float.to_int (Float.round ((float_of_int at -. from) *. t.scale))
  in
  (along t.x x, along t.y y)

let draw t part ~onto ~x ~y =
  if Float.equal t.scale 1. then Canvas.paste onto ~from:part ~x ~y
  else
    let wide, high = shown t in
    let left, top, _, _ = seen t in
    Canvas.paste_picked onto ~from:part ~x ~y
      ~columns:(Array.init wide (fun n -> place t t.x n - left))
      ~rows:(Array.init high (fun n -> place t t.y n - top))
