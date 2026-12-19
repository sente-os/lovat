(** The way the original's films are packed: each picture in blocks of four by
    four pixels out of books of small ones, and most of it as it was in the
    picture before. *)

type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type t

val make : width:int -> height:int -> t
(** Black.
    @raise Invalid_argument where a side is not above zero. *)

val next : t -> string -> (unit, [ `Damaged ]) result
(** Changes the picture into the next one, which these bytes are. Where they are
    damaged, part of it may have changed. *)

val pixels : t -> pixels
(** RGB565, row by row: the picture's own, not a copy. *)

val width : t -> int
val height : t -> int
