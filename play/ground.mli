(** Where one can walk in a mission, and the way from one place to another. *)

type t

val of_sectors : Formats.Sectors.t -> t

val shown_at : t -> x:int -> y:int -> Formats.Place.t list
(** The places one could stand that the map's picture shows at [x], [y], nearest
    to whoever looks at it first: a roof, then the ground it hides. *)

val clear : t -> from:Formats.Place.t -> Formats.Place.t -> bool
(** Whether one place is seen from the other, each as high as an eye or a head
    is: no ground between them rises above the line, and no rock is in it. *)

val seen :
  t ->
  from:Formats.Place.t ->
  far:float ->
  tall:float ->
  float list ->
  (Formats.Place.t * Formats.Place.t) list list
(** Looking from a place each of these ways, in degrees, no further than [far]:
    for each, the stretches of ground, from their near to their far end, where a
    thing that [tall] shows its top. *)

val way :
  t -> from:Formats.Place.t -> Formats.Place.t -> Formats.Place.t list option
(** The places to go through in turn, the last one the place asked for, by the
    shortest way: round what cannot be walked on, never up or down a wall, and
    through no deep water. [None] where there is no way, or either place is not
    one to stand on. *)
