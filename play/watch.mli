(** A guard's eyes: where they turn, whom they see, and whom they stay on. Time
    is in the original's ticks, and an angle in degrees, clockwise on the map
    from the right. *)

type eyes = {
  range : float;
  angle : float;  (** how wide, from one side to the other *)
  sweep : float;  (** how far to each side the head turns *)
  period : float;  (** from one side to the other and back; 0, never *)
}

val usual : eyes
(** Where a mission's script says nothing. *)

type t

val make : eyes -> name:string -> t
(** Guards of different names do not turn their heads together. *)

val range : t -> float

val tall : float
(** How high a guard's eyes are, and a standing man's head. *)

type seen = {
  at : Formats.Place.t;  (** his feet *)
  lying : bool;
  stoops : bool;  (** half as tall as he is *)
}

val sees : Ground.t -> t -> at:Formats.Place.t -> body:float -> seen -> bool
(** Whether a guard whose feet are [at], and who faces [body], sees him now. *)

val look : t -> Formats.Place.t option -> t
(** A tick later, having seen someone there, or nobody. *)

val watching : t -> bool
(** Whether the eyes stay on someone, or on where he was last seen. *)

type patch = {
  outline : Formats.Place.t list;  (** on the ground, its corners in order *)
  near : bool;  (** where one who lies down is seen too *)
}

val view : Ground.t -> t -> at:Formats.Place.t -> body:float -> patch list
(** All the ground where a standing man is seen. *)

val parts : t Form.part list
(** What changes of it in a game, for one that is kept: not the eyes. *)
