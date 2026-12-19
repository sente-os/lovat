(** A mission's map as a picture. *)

val draw :
  Formats.Volumes.t ->
  Formats.Wad.t ->
  (Canvas.t, [ `No_picture of string ]) result
(** Every tile in the file's order, but the hidden ones, whose picture's name
    begins with ['-'], as a ruin does until its house is blown up. *)

val draw_changed :
  Canvas.t ->
  Formats.Volumes.t ->
  Formats.Wad.t ->
  where:Formats.Volumes.tile list ->
  Canvas.t
(** As {!draw}, from the picture of a map that is another only [where] those
    tiles are. That picture stays as it is. A tile whose picture is missing is
    left out, as the game itself lacks some. *)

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
