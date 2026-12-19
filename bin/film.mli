(** A film of the game's, as it plays. *)

type t

val load : Files.t -> string -> (t, string) result
(** As [H_NORU.AVI], from its first picture. *)

val sound : t -> string option
(** All of it, as the bytes of a WAV file. *)

val after : float -> t -> t
val over : t -> bool

val draw : t -> Picture.Canvas.t -> unit
(** The whole canvas. *)
