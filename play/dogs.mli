(** Dogs: they keep to a master, bark, and bite. *)

val on : State.noise list -> State.t -> int -> State.body -> State.t
(** A tick of one, with the noises of the last. *)
