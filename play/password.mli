(** The words that open a mission, as the original gives and takes them: each
    says which mission, and what merit had been earned by then. *)

val make : mission:int -> merit:int -> string option
(** [None] for the first mission, which needs none, and for what is none of the
    campaign's. *)

val read : string -> (int * int) option
(** The mission and the merit. Small letters serve as well, and a nought for the
    letter O. *)
