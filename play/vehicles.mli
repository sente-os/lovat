(** Getting into what rows and drives, going in it and getting out. *)

val riders : State.t -> int -> (int * int) list
(** Who is in it. *)

val board : State.t -> int -> vehicle:int -> State.t
(** He gets into it, where he sits. *)

val vehicle_of :
  State.t ->
  State.body ->
  (int * State.body * Mission.vehicle * Mission.seat) option
(** What he is in, with its number. *)

val get_out : State.t -> int -> towards:Formats.Place.t list -> State.t option
(** He gets out, on the side of those places. *)

val go_by_vehicle :
  State.t ->
  int ->
  run:bool ->
  water:Formats.Place.t option ->
  Formats.Place.t list ->
  State.t
(** He drives there, or gets out to go there. *)

val edges :
  Mission.vehicle -> angle:float -> Formats.Place.t -> Formats.Place.t list
(** Places along its sides, where it stands that way. *)

val travel : State.t -> int -> State.body -> State.t
(** A tick of one that is driven or rowed. *)

val carry_along : State.t -> int -> State.body -> State.t
(** Whoever is in it is where it is. *)
