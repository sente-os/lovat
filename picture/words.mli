(** Words over a picture, in capital letters of our own, as the original's are
    the game's. *)

val draw : Canvas.t -> x:int -> y:int -> size:int -> int -> string -> unit
(** [draw canvas ~x ~y ~size colour words], in the middle of [x], with its top
    at [y], each dot [size] pixels wide, and in black round them. What is
    neither a letter nor a space is left out. *)
