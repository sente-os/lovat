(** A mission as it looks at one moment: its map, and who is on it. *)

type t

type figure = {
  at : Formats.Place.t;
  sprite : Formats.Sprite.t;
  dx : int;  (** the picture's left side from where the figure stands *)
  dy : int;  (** its top from there *)
  mirrored : bool;
  beneath : bool;
      (** the others, as a boat is whoever sits in it, and a body whoever steps
          over it *)
}

val make :
  Formats.Volumes.t -> Formats.Wad.t -> (t, [ `No_picture of string ]) result

val change :
  ?sunk:string list * int ->
  t ->
  Formats.Volumes.swap list ->
  (t, [ `No_picture of string ]) result
(** The scene once the map has changed so, and those volumes are so many pixels
    lower. *)

val volumes : t -> Formats.Volumes.t
(** What the map is made of now. *)

val map : t -> Canvas.t
(** The map with nobody on it. Not a copy. *)

type patch = {
  outline : Formats.Place.t list;  (** its corners, in order *)
  colour : int;  (** RGB565 *)
}
(** A piece of the ground that is tinted. *)

type print = {
  foot : Formats.Place.t;
  way : float;  (** it points, in degrees *)
  age : float;  (** from 0 to 1, when it is as white as the snow *)
}

val draw :
  t ->
  Canvas.t ->
  x:int ->
  y:int ->
  patches:patch list ->
  prints:print list ->
  rings:Formats.Place.t list ->
  figure list ->
  unit
(** Fills the canvas with the part of the map whose top left corner is at [x],
    [y], the patches, the prints in the snow, and the figures, each behind what
    hides it, and each ring round the feet of whoever stands there, hidden by
    nothing but them.
    @raise Invalid_argument where that part is not all within the map. *)
