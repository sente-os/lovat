(** Those who play on one computer, each with settings and kept games of their
    own. *)

type t
(** One of them. *)

val usual : t
(** Whoever gave no name. *)

val named : string -> t option
(** Of letters, digits, spaces and hyphens; capitals or not, it is the same.
    [None] for a name that is empty or has anything else in it. *)

val name : t -> string
(** In capitals; empty for {!usual}. *)

val folder : home:string -> t -> string
(** Where theirs are kept. [home] is the game's own folder, which {!usual} has.
*)

val is_known : home:string -> t -> bool

val last : home:string -> t
(** Who played last; {!usual} if that can't be read. *)

val choose : home:string -> t -> (unit, string) result
(** It is they who play from now on. *)
