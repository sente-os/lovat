type t = { x : float; y : float; z : float }

let looking_down = 40. *. Float.pi /. 180.
let projected t = (t.x, (t.y *. sin looking_down) -. (t.z *. cos looking_down))

let on_map t =
  let x, y = projected t in
  (Float.to_int (Float.round x), Float.to_int (Float.round y))
