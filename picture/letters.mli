(** Words in the original's letters, on a colour they are written on: where a
    letter's edge is soft, it is between the two. *)

val width : Formats.Font.t -> string -> int

val draw :
  Canvas.t ->
  Formats.Font.t ->
  x:int ->
  y:int ->
  ink:Formats.Colour.t ->
  paper:Formats.Colour.t ->
  string ->
  unit
(** In Latin-1, from [x] on, under [y]. What the font has no letter for is left
    out. *)
