(** What the men carry, by the names the missions give it, and their weapons. *)

val knife : string
val hand : string

type gun = { range : float; draw : string; shot : string; after : int }
(** The gun of that name, if it is one. *)

val gun : string -> gun option
(** The gun of that name, if it is one. *)

val drawing : int
(** For how many ticks one is drawn. *)

val lie_down : State.t -> int -> State.t
val stand_up : State.t -> int -> State.t
val decoy : string
val decoy_off : string
val decoy_on : string
val camouflage : string
val diving_gear : string
val dinghy : string
val photograph : string
val first_aid : string

val has : State.body -> string -> bool
(** Is it at hand? *)

val swap_things : State.body -> out:string -> into:string list -> State.body
(** [out] goes from his knapsack, and [into] comes in its place. *)

val aims : State.t -> int -> at:int -> [> `No | `Yes ] option
(** Can he shoot number [at] with what is in his hand? *)

val shoot :
  State.t -> int -> State.body -> string -> gun -> int -> State.body -> State.t
(** One shot of the gun, or that he cannot. *)
