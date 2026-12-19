(** What the player has the men do. *)

val go :
  State.t ->
  int list ->
  run:bool ->
  ?water:Formats.Place.t ->
  Formats.Place.t list ->
  State.t
(** Sends them there, in what they are in, or on foot. *)

val take : State.t -> int -> string option -> State.t
val is_dinghy : State.body -> bool
val can_fold : State.t -> int -> State.body -> int -> bool
val can_lift : State.body -> State.body -> bool
val wounded : State.body -> bool
val heal : State.t -> int -> whom:int -> State.t
val enter : State.t -> int -> house:int -> run:bool -> State.t
val use : State.t -> int -> on:int -> run:bool -> State.t
val embark : State.t -> int -> vehicle:int -> run:bool -> State.t
