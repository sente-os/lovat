(** A place in a mission, as its files give them: [x] to the right, [y] towards
    whoever looks at the map, [z] up. *)

type t = { x : float; y : float; z : float }

val projected : t -> float * float
(** As {!on_map}, and not rounded. *)

val on_map : t -> int * int
(** Where the map's picture shows it. The original looks down at 40 degrees: in
    its maps, a tree's foot is drawn 0.643 of its [y] down, the sine of that. *)

val on_ground : int * int -> t
(** The place at height 0 that the map's picture shows there. *)
