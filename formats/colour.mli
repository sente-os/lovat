(** A colour as a file has it, and as a picture does. *)

type t = { red : int; green : int; blue : int }
(** each from 0 to 255 *)

val on_screen : t -> int
(** In RGB565. *)

val between : t -> t -> part:float -> t
(** [between a b ~part] is [a] where [part] is 0, and [b] where it is 1. *)
