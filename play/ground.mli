(** Where one can walk in a mission, and the way from one place to another. *)

type t

val of_sectors : Formats.Sectors.t -> t

val shown_at : t -> x:int -> y:int -> Formats.Place.t list
(** The places one could stand that the map's picture shows at [x], [y], nearest
    to whoever looks at it first: a roof, then the ground it hides. *)

val water_at : t -> x:int -> y:int -> Formats.Place.t option
(** The water the map's picture shows there, deep or not. *)

val afloat : t -> Formats.Place.t -> bool
(** Whether there is water there. *)

val snow : t -> Formats.Place.t -> bool
(** Whether one who stands there can bury himself. *)

val stands : t -> Formats.Place.t -> step:float -> Formats.Place.t option
(** Where one stands there, no more than [step] higher or lower. *)

val clear : t -> from:Formats.Place.t -> Formats.Place.t -> bool
(** Whether one place is seen from the other, each as high as an eye or a head
    is: no ground between them rises above the line, and no rock is in it. *)

val reached : t -> from:Formats.Place.t -> Formats.Place.t -> bool
(** Whether a blast at one place reaches the other, each as high as it is given:
    no ground between them rises above the line. Rocks that stop a look do not
    stop it, nor does the edge of what the other place is on. *)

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

type stage =
  | On_foot of Formats.Place.t list
  | Climb of { foot : Formats.Place.t; top : Formats.Place.t; up : bool }
      (** the wall between the two *)

val way_over : t -> from:Formats.Place.t -> Formats.Place.t -> stage list option
(** As {!way}, for one who climbs the walls that can be climbed: those only
    where there is no way round. *)
