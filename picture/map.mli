(** A mission's map as a picture. *)

val draw :
  Formats.Volumes.t ->
  Formats.Wad.t ->
  (Canvas.t, [ `No_picture of string ]) result
(** Every tile in the file's order, but the hidden ones, whose picture's name
    begins with ['-'], as a ruin does until its house is blown up. *)
