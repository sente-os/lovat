(** A mission's pictures, [FASE0000.WAD]: palettes, then pictures that each use
    one. *)

type t

type error =
  | Damaged of Input.error
  | Unknown_picture of string
      (** A picture whose name ends in neither [.RLE] nor [.BMP]. *)
  | Bad_picture of string
      (** A picture whose pixels do not fill it, or whose palette is missing. *)

val error_to_string : error -> string
val of_string : string -> (t, error) result

val find : t -> string -> Sprite.t option
(** [find t name] is the picture of that name, as [PISO0000.RLE]. *)

val names : t -> string list
