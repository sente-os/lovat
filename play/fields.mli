(** What the original's scripts say things with, over {!Formats.Script}. *)

module Script = Formats.Script

val action : Script.t list -> string -> Script.t list option
(** The fields of what a thing can do, as [ACVIGILAR], in capitals, wherever it
    is listed. *)

val number : Script.t list -> string -> usual:float -> float
val whole : Script.t list -> string -> usual:int -> int

val is_on : Script.t list -> string -> bool
(** A number above 0. *)

val name : Script.t list -> string -> string option
(** A word that names something, in capitals; [None] for a blank one. *)

val names : Script.t list -> string -> string list
(** One such word or a list of them. *)

val lists : Script.t list -> string -> Script.t list list
(** The lists in that field's list. *)

val pair : Script.t list -> string -> (float * float) option
val places : Script.t list -> string -> Formats.Place.t list

val pictures : Script.t list -> string -> (string * string option) list
(** Pictures by turns: what was, and what is, [NADA] for nothing. *)
