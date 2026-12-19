(** A mission's map as a picture. *)

val draw :
  Formats.Volumes.t ->
  Formats.Wad.t ->
  (Canvas.t, [ `No_picture of string ]) result
(** Every tile in the file's order, but the hidden ones, whose picture's name
    begins with ['-'], as a ruin does until its house is blown up. *)

val hidden : Formats.Volumes.tile -> bool
(** Whether the tile is one of the hidden ones. *)

val pixel :
  Formats.Sprite.t ->
  Formats.Volumes.tile ->
  x:int ->
  y:int ->
  Formats.Sprite.pixel
(** What the tile, showing that picture, has at a place on the map's picture:
    outside the tile, clear. *)

val furthest_first : Formats.Volumes.volume -> Formats.Volumes.volume -> int
(** The order to draw them in. *)
