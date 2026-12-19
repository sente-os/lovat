(** A game together as one computer has it: the lines to the others, and its
    player's part in it. A host has the whole of it, and nothing here waits. *)

type t

val host : ?port:int -> name:string -> unit -> (t, string) result

val visit : ?port:int -> name:string -> string -> (t, string) result
(** The host at that address. *)

val is_host : t -> bool
val guest : t -> Guest.t

val is_lost : t -> bool
(** The line to the host is no more, and it was not he who refused. *)

val after : t -> float -> t * Guest.gone_by option
(** That many ticks later: what has come is heard, and what there is to say is
    sent. *)

(** {1 What a player does} *)

val loaded : t -> Play.World.t -> t
(** As {!Guest.loaded}. *)

val say : t -> Message.from_guest -> t

(** {1 What the host does}

    From another, these do nothing. *)

val choose : t -> int option -> t

val ready : t -> men:int list -> (unit, Host.unready) result
(** Never, for another. *)

val begin_ : t -> halts:bool -> state:Play.Form.value option -> t
val close : t -> unit
