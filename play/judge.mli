(** Whether a mission is won or lost, and how well. *)

val on : State.t -> State.t
(** A tick of it. *)

val merit : State.t -> int
(** From 0 to 3: by the time it took, and by what the men have suffered. *)
