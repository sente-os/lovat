(** A picture as the names of those who made the game are in, [.PCX]: 256
    colours in runs. Pure green is clear. *)

type error =
  | Damaged of Input.error
  | Unknown_kind  (** not of 256 colours in one plane *)

val error_to_string : error -> string
val of_string : string -> (Sprite.t, error) result
