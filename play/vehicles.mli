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

val can_drive : State.body -> Mission.vehicle -> bool
val driver : State.t -> int -> Mission.vehicle -> int option
val on_water : Mission.vehicle -> bool

val hostile : State.t -> int -> bool
(** An enemy is in it, or at it where it is a gun. *)

val follow_route : State.t -> int -> State.body -> State.t
(** A tick of one that goes by a route: its own, or that of who drives it. *)

val in_the_way :
  State.t ->
  int ->
  Mission.vehicle ->
  angle:float ->
  Formats.Place.t ->
  (int * State.body) list
(** Who and what stands where it would be there. *)

val out_at : Mission.vehicle -> float
(** How far from its middle one gets out of it. *)
