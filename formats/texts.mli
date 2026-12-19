(** The words the original shows, [.STR]: each with a key of four letters. *)

type t

val of_string : string -> t
(** A line that begins with no key is left out. *)

val find : t -> string -> string option
(** [find t "PLAC"] is the text of the first line of that key, in Latin-1, with
    nothing from a [#] on, which is a remark. *)
