(** The program's one window, in SDL2: it shows a picture, and says what the
    keys and the mouse do. Called from one thread alone. *)

type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
(** RGB565, row by row. *)

type t
type error = Sdl of string  (** what SDL2 says *)

val error_to_string : error -> string

val open_ :
  title:string ->
  full:bool ->
  smallest:int * int ->
  largest:int * int ->
  int * int ->
  (t, error) result
(** A window of that width and height, or as much of it as the screen has room
    for, which the player can make any size between the other two; or the whole
    screen, at the size it has, if it is to be [full]. The mouse has no pointer
    over it: the picture is to show one. *)

val close : t -> unit

type click = {
  at : int * int;  (** in the window *)
  double : bool;  (** the second of two *)
  shift : bool;  (** with Shift held down, as the others *)
  control : bool;
  alt : bool;
}

type key =
  | Char of char
      (** a small letter, a digit, a space, a hyphen or a full stop *)
  | Control of char  (** a small letter, with Control held down *)
  | F of int  (** from 1 *)
  | Arrow of [ `Up | `Down | `Left | `Right ]
  | Enter
  | Escape
  | Tab
  | Backspace

type zoom = In | Out | Normal

type input = {
  quit : bool;  (** the window was closed *)
  left : bool;  (** held down now, as each is, and the arrow keys alike *)
  right : bool;
  up : bool;
  down : bool;
  zoom : zoom option;
      (** plus, minus or star is held down, on the number pad or not *)
  shift_held : bool;
  control_held : bool;
  mouse : (int * int) option;
      (** where in the window, while the mouse is over it *)
  click : click option;  (** the left button's last *)
  marking : bool;  (** the right button is held down *)
  typed : key list;  (** each once, however long it is held *)
  size : int * int;  (** the window's width and height now *)
}

val input : t -> input
(** What has happened since it was last asked. *)

val show : t -> pixels -> width:int -> height:int -> (unit, error) result
(** Shows the picture of that size over the whole window, and waits for the
    screen's next refresh, or where the system cannot say when that is, until 8
    ms have passed since the last.
    @raise Invalid_argument where there are not so many pixels. *)

val seconds : unit -> float
(** Since SDL2 began: for how long a thing took. *)
