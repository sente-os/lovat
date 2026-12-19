(** What the men carry, by the names the missions give it, and their weapons. *)

val knife : string
val cutters : string
val hand : string
val syringe : string
val insignia : string
val uniform : string
val time_bomb : string
val remote_bomb : string
val detonator : string
val trap : string

type gun = {
  range : float;
  draw : string;
  shot : string;
  after : int;  (** ticks until the next *)
  damage : int;
  harm : Harm.harm;
  spends : int;  (** rounds, at each shot *)
  noise : (string * float) option;  (** and how far it is heard *)
}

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

val gain : State.body -> string -> int -> State.body
(** So many rounds more for a weapon, and the weapon if he had none. *)

val lasts : State.body -> string -> for_:int -> bool
(** Whether he has so many rounds left for it. *)

val kind_of : State.body -> string option
(** What a bomb or a trap is called in a knapsack. *)

val packed : State.t -> int -> string -> int list
(** The bombs or traps of that name he has with him, by their numbers. *)

val waiting : State.t -> int list
(** The bombs laid that the detonator sets off, the oldest first. *)

val at_hand : State.t -> int -> State.body -> string list
(** What he can use now. *)

val count : State.t -> int -> State.body -> string -> int option
(** How many of it are left, of what can run out. *)

val throws : State.t -> int -> at:Formats.Place.t -> [> `No | `Yes ] option
(** Whether a grenade he holds gets there. *)

val throw : State.t -> int -> at:Formats.Place.t -> State.t

val aims : State.t -> int -> at:int -> [> `No | `Yes ] option
(** Can he shoot number [at] with what is in his hand? *)

val shoot :
  State.t -> int -> State.body -> string -> gun -> int -> State.body -> State.t
(** One shot of the gun, or that he cannot. *)
