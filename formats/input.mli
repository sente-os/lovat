(** Numbers and pieces read from a file's bytes, little-endian as the original
    writes them. Every read is checked. *)

type error = Truncated of { at : int; wanted : int }

val error_to_string : error -> string

val u16 : string -> int -> (int, error) result
(** [u16 s at] is the unsigned 16-bit number at [at]. *)

val u32 : string -> int -> (int, error) result
(** [u32 s at] is the unsigned 32-bit number at [at]. *)

val piece : string -> at:int -> length:int -> (string, error) result

val name : string -> at:int -> length:int -> (string, error) result
(** [name s ~at ~length] is the text of a field of [length] bytes, up to its
    first zero byte, in capitals: the original's names are matched whatever
    their case. *)
