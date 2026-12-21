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

val can_collect : State.body -> State.body -> bool
(** Whether there is something for him in it. *)

val collect : State.t -> int -> from:int -> run:bool -> State.t
val can_distract : State.body -> State.body -> bool
val wounded : State.body -> bool
val heal : State.t -> int -> whom:int -> State.t
val enter : State.t -> int -> house:int -> run:bool -> State.t
val use : State.t -> int -> on:int -> run:bool -> State.t
val embark : State.t -> int -> vehicle:int -> run:bool -> State.t

val work : State.t -> int -> on:int -> run:bool -> State.t
(** He goes to it and throws the switch, opens the gate or climbs the ladder. *)

val climb : State.t -> int -> Ground.wall list -> run:bool -> State.t
(** He goes to the first of them that he can get to, and over it. *)

val fire : State.t -> int -> at:Formats.Place.t -> State.t
(** With the gun of what he is in. *)

val has_gun : State.t -> int -> [ `Stands | `Goes ] option
(** Whether what he is in has one, and whether it can go elsewhere. *)
