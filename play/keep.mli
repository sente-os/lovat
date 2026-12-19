(** A mission that was begun, written down to be gone on with. Only what has
    changed since it began is: the rest is in the game's own files, and read
    from there again. *)

val write : State.t -> from:State.t -> Form.value
(** [from] is the same mission as it begins. *)

val read : Form.value -> from:State.t -> State.t option
(** [None], if it is not of that mission, or damaged. *)
