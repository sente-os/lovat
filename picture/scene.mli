(** A mission as it looks at one moment: its map, and who is on it. *)

type t

type figure = {
  at : Formats.Place.t;
  sprite : Formats.Sprite.t;
  dx : int;  (** the picture's left side from where the figure stands *)
  dy : int;  (** its top from there *)
  mirrored : bool;
}

val make :
  Formats.Volumes.t -> Formats.Wad.t -> (t, [ `No_picture of string ]) result

val map : t -> Canvas.t
(** The map with nobody on it. Not a copy. *)

val draw :
  t ->
  Canvas.t ->
  x:int ->
  y:int ->
  rings:Formats.Place.t list ->
  figure list ->
  unit
(** Fills the canvas with the part of the map whose top left corner is at [x],
    [y], and the figures on it, each behind what hides it, and each ring round
    the feet of whoever stands there, hidden by nothing but them.
    @raise Invalid_argument where that part is not all within the map. *)
