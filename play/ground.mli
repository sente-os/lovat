(** Where one can walk in a mission, and the way from one place to another. *)

type t

val of_sectors : Formats.Sectors.t -> t

val shown_at : t -> x:int -> y:int -> Formats.Place.t list
(** The places one could stand that the map's picture shows at [x], [y], nearest
    to whoever looks at it first: a roof, then the ground it hides. *)

val water_at : t -> x:int -> y:int -> Formats.Place.t option
(** The water the map's picture shows there, deep or not. *)

val surface : t -> Formats.Place.t -> Formats.Place.t option
(** The water there, the nearest to its height, if there is any. *)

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

val flies : t -> from:Formats.Place.t -> Formats.Place.t -> bool
(** As {!reached}, but the edge of what the other place is on stops it, as a
    building does a shell that is not aimed at it. *)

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

(** {1 Its parts}

    The map is cut into parts that are all ground of one kind. *)

val within : t -> string -> Formats.Place.t -> bool
(** Whether the place is in the zone of that name, in capitals. *)

val side_near : t -> float * float -> (Formats.Place.t * Formats.Place.t) option
(** The side of a part that is nearest to a place, by its ends. *)

val crosses :
  Formats.Place.t * Formats.Place.t ->
  from:Formats.Place.t ->
  Formats.Place.t ->
  bool
(** Whether a step goes over it. *)

val shut : t -> Formats.Place.t -> bool
(** Nobody can walk there, as at a gate that is shut or on a rock. *)

val same_part : t -> Formats.Place.t -> Formats.Place.t -> bool

val top_part : t -> x:float -> y:float -> Formats.Place.t option
(** On the uppermost of those there. *)

val opened : t -> Formats.Place.t -> open_:bool -> t
(** With the part that holds the place open to whoever walks, or shut. *)

val see_through : t -> Formats.Place.t -> t
(** With that part no longer in the way of a look. *)

type stage =
  | On_foot of Formats.Place.t list
  | Climb of { foot : Formats.Place.t; top : Formats.Place.t; up : bool }
      (** the wall between the two *)

val way_over : t -> from:Formats.Place.t -> Formats.Place.t -> stage list option
(** As {!way}, for one who climbs the walls that can be climbed: those only
    where there is no way round. *)

type wall = { foot : Formats.Place.t; top : Formats.Place.t }
(** Where one stands under it to climb it, and on top. *)

val walls_at : t -> x:int -> y:int -> wall list
(** Those that can be climbed whose sides the map's picture shows there, nearest
    to whoever looks at it first, each at that place along it. *)

val up_or_down : t -> from:Formats.Place.t -> wall -> stage list option
(** To the wall and over it, from whichever of its two ends one is level with.
    [None] where there is no way to it. *)

(** {1 In a kept game} *)

val changes : t -> from:t -> (int * bool * bool) list
(** Each part that is not as it was in [from], by its number: whether one can
    walk there, and whether it is in the way of a look. *)

val changed : t -> (int * bool * bool) list -> t option
(** With those parts so. [None], where one is not there. *)
