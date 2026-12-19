type t = { x : float; y : float; z : float }

let looking_down = 40. *. Float.pi /. 180.

let on_map t =
  let down = (t.y *. sin looking_down) -. (t.z *. cos looking_down) in
  (Float.to_int (Float.round t.x), Float.to_int (Float.round down))
