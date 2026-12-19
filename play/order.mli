(** What the player tells a commando to do. *)

val go :
  Ground.t -> run:bool -> Formats.Place.t list -> Mission.one -> Mission.one
(** Goes to the first of the places there is a way to, walking or running.
    Whoever lies on the ground crawls there. Nothing changes where there is no
    way to any. *)

val go_together :
  Ground.t ->
  run:bool ->
  Formats.Place.t list ->
  Mission.one list ->
  Mission.one list
(** As {!go}, each to a spot of his own around the place. *)

val lie_down : Mission.one -> Mission.one
(** And crawl on, if he was going somewhere. *)

val stand_up : Mission.one -> Mission.one
