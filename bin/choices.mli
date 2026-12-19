(** A title over lines that one of is chosen from, as every menu of the
    original's is: where each line is, and how they look. *)

type look = {
  behind : Picture.Canvas.t;
  large : Picture.Banner.t;  (** the title's letters *)
  chosen : Picture.Banner.t;
  plain : Picture.Banner.t;
  pointer : Formats.Sprite.t option;
}

val under :
  look -> size:int * int -> at:int -> string list -> int * int -> int option
(** The line at that place in a window of that [size], where line [at] is
    chosen. *)

val lay_behind : look -> Picture.Canvas.t -> unit
(** The picture, over all of it. *)

val title : look -> Picture.Canvas.t -> x:int -> y:int -> string -> unit
val line : look -> Picture.Canvas.t -> x:int -> y:int -> string -> unit

val lay :
  look -> Picture.Canvas.t -> title:string -> at:int -> string list -> unit

val lay_pointer : look -> Picture.Canvas.t -> (int * int) option -> unit
