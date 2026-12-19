(** A picture of the original's: each pixel a colour of a palette, shown whole,
    half shown, or not at all. *)

type pixel =
  | Clear
  | Half of int
  | Whole of int
      (** A colour is RGB565, as the original draws on its screen. *)

type t

val width : t -> int
val height : t -> int

val pixel : t -> x:int -> y:int -> pixel
(** @raise Invalid_argument outside the picture. *)

val make :
  width:int ->
  height:int ->
  palette:int array ->
  colours:Bytes.t ->
  cover:Bytes.t ->
  (t, [ `Sizes_differ ]) result
(** [colours] and [cover] hold a byte a pixel, row by row: its place in
    [palette], of 256 colours, and ['\000'] for clear, ['\001'] for half,
    anything else for whole. The picture keeps both: they are not changed after.
*)

val part : t -> x:int -> y:int -> width:int -> height:int -> t option
(** What of the picture is within that, from [x], [y]: [None], where nothing is.
*)

val recoloured : t -> int array -> t
(** The same picture with another palette.
    @raise Invalid_argument where that is not of 256 colours. *)
