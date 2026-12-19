(** The order the missions are played in, by the numbers the game's files give
    them. *)

val missions : int list

val training : int list
(** One man each, in the camp. *)

val is_training : int -> bool
val first : int

val next : int -> int option
(** The mission after that one; [None] after the last, and for a training
    mission. *)

val rank_for : int -> int
(** The rank that mission is given to nobody below. *)

val place : int -> int option
(** How many come before it. *)
