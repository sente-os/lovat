(** A picture being drawn: RGB565 pixels, row by row, as SDL2 shows them. *)

type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type t

val create : width:int -> height:int -> t
(** Black.
    @raise Invalid_argument where a side is not above zero. *)

val width : t -> int
val height : t -> int

val pixels : t -> pixels
(** The canvas's own pixels, not a copy. *)

val set : t -> x:int -> y:int -> int -> unit
(** Outside the canvas, nothing. *)

val mix : t -> x:int -> y:int -> int -> unit
(** [mix t ~x ~y colour] is halfway between what is there and [colour]. Outside
    the canvas, nothing. *)

val to_ppm : t -> string
(** The picture as a PPM file. *)
