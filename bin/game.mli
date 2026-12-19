(** A mission of the original's, read from its folder, and everyone in it. *)

type t

val load : folder:string -> mission:int -> (t, string) result
val width : t -> int
val height : t -> int

val start : t -> int * int
(** Where on the map's picture the player's first commando stands; its middle,
    where there is none. *)

val after : float -> t -> t
(** [after seconds t] is the mission that much later. *)

val draw : t -> Picture.Canvas.t -> x:int -> y:int -> unit
(** As {!Picture.Scene.draw}. *)
