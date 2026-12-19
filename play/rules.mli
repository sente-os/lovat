(** What happens in one mission alone, by its number: it is in the original's
    program, and not in its scripts. *)

val heard : State.t -> State.news -> State.t
(** What follows from it. *)

val watch : State.t -> State.t
(** What follows from how things stand. *)

val is_done : State.body -> bool
(** It has blown up, or died. *)

val has_gone : State.body -> bool
(** And its explosion is over. *)

val goal_is : State.t -> (State.body -> bool) -> string -> bool
(** Whether all of that name are so: never, where there is none. *)

val finish_with : State.t -> ?after:int -> State.verdict -> State.t
(** That is the verdict, so many ticks later, unless there is one already. *)

val run_belt : State.t -> State.t
(** A tick of the mine's belt. *)
