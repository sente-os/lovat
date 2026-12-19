type t = { rest : float; shown : float; speed : float; out : bool }

(* Parts of its width in a tick, and how much faster after each. *)
let slowest = 0.05
let faster = 0.05
let fastest = 0.4

let away ~width ~height =
  let rest = if height >= width then 0.2 else 0.13 in
  { rest; shown = rest; speed = slowest; out = false }

let pull t = if t.out then t else { t with out = true; speed = slowest }

let after ticks ~over t =
  let t =
    if t.out && not over then { t with out = false; speed = slowest } else t
  in
  let far = t.speed *. ticks in
  let speed = Float.min fastest (t.speed +. (faster *. ticks)) in
  let shown =
    if t.out then Float.min 1. (t.shown +. far)
    else Float.max t.rest (t.shown -. far)
  in
  { t with shown; speed }

let is_out t = t.out
let shown t = t.shown
