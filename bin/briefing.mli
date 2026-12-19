(** What is shown and said before a mission: its film, its pictures, and the
    Colonel's talk over the map. *)

type t

val load :
  Files.t -> Game.t -> script:string -> size:int * int -> (t, string) result
(** As [BRIE0001.SCR]. *)

type sound =
  | Music of string
  | Tell of string  (** both are files of the game's *)
  | Film_sound of string  (** the bytes of a WAV file *)
  | Hush

val after : float -> telling:bool -> Window.input -> t -> t * sound list
(** [telling], while what was last told, or the film's sound, is still heard. *)

val over : t -> bool
val draw : t -> Picture.Canvas.t
