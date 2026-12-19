(** Into houses and out of them. *)

val door_open : int
(** How far a door opens, in ticks. *)

val doorsteps : State.t -> State.body -> Formats.Place.t list
(** The places before its doors. *)

val order_out :
  State.t -> int list -> run:bool -> Formats.Place.t list -> State.t
(** Those who are in houses come out, to go to those places. *)

val go_in : State.t -> int -> house:int -> State.t
(** He is in that house now. *)

val come_outside :
  State.t -> int -> State.body -> places:Formats.Place.t list -> State.t
(** He is before its door, on his way to those places. *)
