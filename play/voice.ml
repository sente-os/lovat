type line = Chosen | Goes | Does | Refuses | Hurt | Dies

module Turns = Map.Make (String)

type t = int Turns.t
(** by the sounds' first letters: the place in the order *)

let start = Turns.empty

(* Which of a man's four sounds for it comes after which. *)
let order = [| 0; 1; 2; 3; 1; 3; 0; 2; 3; 1; 2; 0; 2; 0; 3; 1 |]

(* And the place in it that he begins at. *)
let man_of = function
  | "COMANDO" -> Some ("GB", 0)
  | "FRANCOT" -> Some ("SN", 1)
  | "LANCHERO" -> Some ("MA", 2)
  | "ARTIFIC" -> Some ("SA", 3)
  | "CONDUC" -> Some ("DR", 4)
  | "ESPIA" -> Some ("SP", 5)
  | "PILOTO" -> Some ("PI", 6)
  | "PRESO" -> Some ("PR", 7)
  | _ -> None

let letters = function
  | Chosen -> "SE"
  | Goes -> "MV"
  | Does -> "NM"
  | Refuses -> "IM"
  | Hurt -> "SD"
  | Dies -> "DI"

let next t ~has name line =
  match man_of name with
  | None -> (t, None)
  | Some (man, first) -> (
      let kind = man ^ letters line in
      let length = Array.length order in
      let from = Option.value (Turns.find_opt kind t) ~default:first in
      let sound place =
        Printf.sprintf "%s%02d" kind (order.(place mod length) + 1)
      in
      let places = List.init length (fun n -> from + n) in
      match List.find_opt (fun place -> has (sound place)) places with
      | Some place ->
          (Turns.add kind ((place + 1) mod length) t, Some (sound place))
      | None -> (t, None))
