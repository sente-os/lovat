(** The guns of vehicles, and those that stand. *)

val turret : State.body -> (Mission.turret * Mission.drive) option

val taken : State.t -> int -> bool
(** One of the player's men is in it. *)

val burst : State.t -> int -> State.body -> State.burst -> State.t
(** A tick of a burst of fire, of whoever fires it. *)

val aim : State.t -> int -> ?whom:int -> Formats.Place.t -> State.t
(** The vehicle's gun is to shoot there once, or at number [whom]. *)

val on : State.t -> int -> State.body -> State.t
(** A tick of a vehicle's gun. *)

val keep_watch : State.t -> int -> State.body -> State.t
(** A tick of a boat that is its own gunner. *)

val torpedoes_left : State.body -> int

val run_torpedoes : State.t -> State.t
(** All that are on their way. *)
