(** What some do besides their rounds: engineers, the keepers of barriers, who
    answers a telephone, and who follows another. *)

val on :
  State.noise list ->
  (State.body -> bool) ->
  State.t ->
  int ->
  State.body ->
  State.t
(** A tick of one, with the noises of the last, and whether someone sees one of
    the player's men or a dead comrade. *)

val told : State.t -> string -> State.t
(** An event. *)
