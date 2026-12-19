(** Where one can walk in a mission, and the way from one place to another. *)

type t

val of_sectors : Formats.Sectors.t -> t

val shown_at : t -> x:int -> y:int -> Formats.Place.t list
(** The places one could stand that the map's picture shows at [x], [y], nearest
    to whoever looks at it first: a roof, then the ground it hides. *)

val way :
  t -> from:Formats.Place.t -> Formats.Place.t -> Formats.Place.t list option
(** The places to go through in turn, the last one the place asked for, by the
    shortest way: round what cannot be walked on, never up or down a wall, and
    through no deep water. [None] where there is no way, or either place is not
    one to stand on. *)
