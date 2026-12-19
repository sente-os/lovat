(** The parts of a map's picture that something can be done to, [MAPA0000.POL]:
    in the original's files, the fences that can be cut. *)

type t = {
  name : string;
  kind : int;  (** what can be done: 1, cut it *)
  corners : (int * int) list;  (** in order, on the map's picture *)
}

type error = Bad_line of { line : int; text : string } | Ends_early

val error_to_string : error -> string
val of_string : string -> (t list, error) result

val holds : t -> int * int -> bool
(** Whether the place is within its corners, whatever its shape. *)
