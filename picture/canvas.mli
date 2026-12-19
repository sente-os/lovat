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

val clear : t -> unit
(** Black again. *)

val set : t -> x:int -> y:int -> int -> unit
(** Outside the canvas, nothing. *)

val mix : t -> x:int -> y:int -> int -> unit
(** [mix t ~x ~y colour] is halfway between what is there and [colour]. Outside
    the canvas, nothing. *)

val mix_within : t -> (float * float) list -> int -> unit
(** {!mix}es each pixel whose middle is within a shape with no corner pointing
    in, given by its corners in order. Shapes side by side share no pixel. *)

val lay : t -> x:int -> y:int -> Formats.Sprite.pixel -> unit
(** A picture's pixel over what is there, by {!set} or {!mix}. *)

val copy_part : from:t -> x:int -> y:int -> t -> unit
(** [copy_part ~from ~x ~y t] fills [t] with the part of [from] whose top left
    corner is at [x], [y].
    @raise Invalid_argument where that part is not all within [from]. *)

val paste : t -> from:t -> x:int -> y:int -> unit
(** [from] whole, its top left corner at [x], [y]. Outside the canvas, nothing.
*)

val paste_picked :
  t -> from:t -> x:int -> y:int -> columns:int array -> rows:int array -> unit
(** As {!paste}, of the picture that has these columns and rows of [from], each
    as often as it is named: one larger or smaller than it. Those that [from]
    has not are the nearest it has. *)

val paste_whole :
  t -> from:pixels -> width:int -> height:int -> wide:float -> unit
(** The whole of a picture that has so many pixels, as large as there is room
    for, in the middle, and black round it. [wide] is how wide it is to look for
    its height. *)

val blend : t -> t -> t -> part:float -> unit
(** [blend t a b ~part] fills [t] with what is between [a], where [part] is 0,
    and [b], where it is 1.
    @raise Invalid_argument where they differ in size. *)

val box : t -> left:int -> top:int -> right:int -> bottom:int -> int -> unit
(** The line round a box, through these pixels. *)

val lay_sprite :
  t -> ?mirrored:bool -> ?from:int -> x:int -> y:int -> Formats.Sprite.t -> unit
(** {!lay}s a picture whose top left corner is at [x], [y], from its row [from]
    down. *)

val to_ppm : t -> string
(** The picture as a PPM file. *)
