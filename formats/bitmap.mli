(** A picture in a file of its own: a Windows bitmap of 256 colours, or the
    original's own [.RLE], which is a bitmap's header and colours with {!Runs}
    for its pixels, from the top row down. *)

type error =
  | Damaged of Input.error
  | Unknown_kind  (** Not a bitmap of 256 colours packed in a way known. *)
  | Bad_pixels  (** They do not fill the picture, or go past it. *)

val error_to_string : error -> string
val of_string : string -> (Sprite.t, error) result
