(** What the enemy sees, hears, thinks and does. *)

val burst : State.t -> int -> State.body -> State.burst -> State.t
(** A tick of a burst of fire. *)

val seen_by : State.t -> State.body -> Mind.seen list
(** What he sees. *)

val at_door : State.t -> State.body -> int -> bool
(** Is he at a door of that house? *)

val think :
  State.noise list -> Mind.seen list State.People.t -> State.t -> int -> State.t
(** A tick of a soldier who looks and listens. *)

val resume : State.t -> int -> State.body -> State.t
(** He goes back to his round. *)
