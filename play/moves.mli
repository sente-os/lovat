(** On foot: one man or several along a way, and over walls and ladders. *)

val walk : State.t -> int list -> run:bool -> Formats.Place.t list -> State.t
(** Sends them there on foot, each to his own place. *)

val climber : State.body -> bool
(** Whether he can climb walls now. *)

val climb_on : State.t -> int -> State.body -> State.t
(** A tick of one who climbs, or goes on to the next wall. *)

val off_by : float -> float
(** The same angle, from -180 to 180. *)
