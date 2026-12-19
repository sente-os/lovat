(** What a man was sent to do, done once he is there. *)

val on_errand : State.t -> int -> State.body -> State.t
(** A tick of one who was sent to do something. *)

val dive_on : State.t -> int -> State.body -> State.t
(** A tick of one under water. *)

val hide_on :
  Mind.seen list State.People.t -> State.t -> int -> State.body -> State.t
(** A tick of one who hides, or is found. *)

val gone_to :
  State.t ->
  State.body ->
  float ->
  Formats.Place.t ->
  gait:Mission.gait ->
  State.body
(** He has gone on for a tick towards that place. *)

val leave_round : State.body -> State.body
(** He leaves his round, to come back to it later. *)

val fold_up : State.t -> int -> State.body -> State.t
(** A tick of a dinghy that is being folded. *)
