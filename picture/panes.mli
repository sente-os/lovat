(** How the room for the map is divided between several views of it. *)

type t

val one : t

val count : t -> int
(** How many views there are. *)

val pressed : int -> t -> t
(** [pressed key t] is how the original's key F2 to F7 divides it: F2 into one,
    and each after it into one more. The same key again goes on to the next way
    of so many. *)

val rooms :
  t ->
  left:int ->
  top:int ->
  width:int ->
  height:int ->
  (int * int * int * int) list
(** Each one's left, top, width and height, none of them empty, with a line
    between them. *)
