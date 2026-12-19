(** The program's one window, in SDL2: it shows part of a picture, and says what
    the keys and the mouse do. Called from one thread alone. *)

type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
(** RGB565, row by row. *)

type t
type error = Sdl of string  (** what SDL2 says *)

val error_to_string : error -> string

val open_ : title:string -> width:int -> height:int -> (t, error) result
(** A window that shows [width] by [height] of a picture's pixels, scaled to the
    window's size. The mouse has no pointer over it: the picture is to show one.
*)

val close : t -> unit

type click = {
  at : int * int;  (** in what is shown *)
  double : bool;  (** the second of two *)
  shift : bool;  (** with Shift held down *)
}

type input = {
  quit : bool;  (** the window was closed, or Escape pressed *)
  left : bool;  (** held down now, as each is, and the arrow keys alike *)
  right : bool;
  up : bool;
  down : bool;
  mouse : (int * int) option;
      (** where in what is shown, while the mouse is over the window *)
  click : click option;  (** the left button's last *)
  marking : bool;  (** the right button is held down *)
  typed : string;
      (** letters, in small ones, digits, and ['\n'] for Enter, each once *)
}

val input : t -> input
(** What has happened since it was last asked. *)

val show :
  t -> pixels -> picture_width:int -> x:int -> y:int -> (unit, error) result
(** Shows the part of the picture whose top left corner is at [x], [y], and
    waits for the screen's next refresh, or where the system cannot say when
    that is, until 8 ms have passed since the last.
    @raise Invalid_argument where that part is not all within the picture. *)

val seconds : unit -> float
(** Since SDL2 began: for how long a thing took. *)
