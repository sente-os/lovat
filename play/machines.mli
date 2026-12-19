(** Switches, gates, barriers, bridges, telephones, petrol, mines and ladders.
*)

val device : State.body -> Device.t option

val can_work : State.body -> State.body -> bool
(** Whether he can work it by hand. *)

val work : State.t -> int -> on:int -> State.t
(** He throws the switch, opens the gate, rings the telephone, climbs the
    ladder. *)

val throw_switch : State.t -> int -> State.body -> State.t

val places : State.t -> State.body -> State.body -> Formats.Place.t list
(** Where he can stand to work it. *)

val within_reach : State.body -> State.body -> bool

val turn_named : State.t -> string -> open_:bool -> State.t
(** The barrier or gate of that name is to open or shut. *)

val free : State.t -> (State.body -> bool) -> State.t
(** Those prisoners can be led. *)

val on : State.t -> int -> State.body -> State.t
(** A tick of one. *)

val told : State.t -> string -> State.t
(** An event: the gates that wait for it open or shut. *)

val honked : State.t -> Formats.Place.t -> bool
(** A vehicle has sounded its horn near there. *)

val break_barrier : State.t -> Formats.Place.t -> reach:float -> State.t
(** A vehicle runs into what bars its way there. *)
