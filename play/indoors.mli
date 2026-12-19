(** What goes on in houses: who waits there, who follows him in, and the door.
*)

val open_and_shut : Mind.seen list State.People.t -> State.t -> int -> State.t
(** A tick of a door. *)

val indoors_on : State.t -> 'a -> State.body -> State.t
(** A tick of one in a house. *)

val stay_on : State.t -> int -> State.body -> State.t
(** A tick of the stay of one in a house. *)
