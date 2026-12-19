(** Events: what sends them, and who leaves a house or takes another route at
    one. *)

val deliver : State.t -> string -> int option -> State.t
(** To that one, or to all who wait for it. *)

val take : State.t -> int -> Route.t -> State.t
(** He takes this route from where he is. *)

val way_called : State.body -> string -> Route.t option

val asked : State.t -> int -> State.body -> State.t
(** What he does at a stop of his route, and whether he has left the map. *)

val out_of_doors : State.t -> int -> State.body -> State.t
(** A tick of one who waits in a house. *)

val alarms : State.t -> State.noise list -> State.t
(** The noises of the last tick in the parts of the map that mind them. *)

val listeners : State.t -> State.noise list -> State.t

val trips : State.t -> int -> State.body -> State.t
(** The lines he has crossed in this tick. *)
