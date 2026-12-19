(** Someone's way through a mission: standing, or walking a route from stop to
    stop. Time is in the original's ticks, and a speed is how far one goes in a
    tick. *)

type stop = {
  at : Formats.Place.t;
  wait : float;  (** how long one stays there *)
  angle : float option;  (** the way one faces there *)
}

type ending =
  | Round  (** from the last stop to the first again *)
  | Back  (** back through the stops, and so on *)
  | Stay

type t

val standing : Formats.Place.t -> angle:float -> t

val along :
  stop list -> ending -> speed:float -> from:Formats.Place.t -> angle:float -> t
(** Walks from [from] to the first stop, then on. Stands where there is nowhere
    to go, or no speed to go at. *)

val after : float -> t -> t
(** [after ticks t] is [t] that much later. *)

val at_speed : float -> t -> t
(** The same way at another speed, above 0. *)

val at : t -> Formats.Place.t

val angle : t -> float
(** In degrees, from the right and clockwise on the map. *)

val walked : t -> float
(** How far, since it began: what moves the legs. *)

val moving : t -> bool
