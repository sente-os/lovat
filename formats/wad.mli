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

val find_as : t -> string -> palette:string -> Sprite.t option
(** [find_as t name ~palette] is that picture in the colours of the palette of
    that name, as [P_PISTOL.PAL]: the original shows a pressed button so. *)

val names : t -> string list
