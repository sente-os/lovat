(** The player's screen: a mission, the part of its map that is seen, what lies
    over it, and what the mouse and the keys do. *)

type t

val make : Game.t -> briefed:bool -> int * int -> t
(** Of that width and height. It begins with the notes of the briefing, unless
    the player is [briefed] already. *)

val largest : Game.t -> int * int
(** A larger one has no more of the map to show. *)

val game : t -> Game.t

val seen_out : t -> float
(** For how many seconds the mission has been over. *)

val prefer : t -> halts:bool -> warns:bool -> t
(** As {!Game.prefer}. *)

type ask =
  | For_menu
  | Keep  (** the game as it stands, quickly *)
  | Take_up  (** the one that was kept so *)
  | Hold  (** or go on, of a game together *)

(** Whether the mission goes by on its own, and waits while a page lies over it,
    or as the others' does. *)
type time = Own | Shared of Party.Guest.gone_by option

val after : float -> time -> Window.input -> t -> t * ask option
(** And what the player asks for, that is not of the mission. *)

(** That many seconds later, with what the player did meanwhile. While a page
    lies over it, the mission waits. *)

val tell : t -> string -> t
(** Those words over it, for a moment. *)

val share : t -> mine:int list -> t
(** As {!Game.share}. *)

val asked : t -> t * Play.Command.t list * int option
(** As {!Game.asked}. *)

val notice : t -> string list -> t
(** Those lines over it, until there are others. *)

val look_along : t -> float -> t
(** From the map's top left corner, at 0, to its bottom right one, at 1. *)

val cues : t -> Play.World.cue list
(** What is heard of the time the last {!after} took. *)

val said : t -> (string * Play.Voice.line) list
(** As {!Game.said}, of that time. *)

val middle : t -> int * int
(** On the map's picture, of what is seen. *)

val across : t -> int
(** How wide the part that is seen is, on the map's picture. *)

val zoomed : t -> float -> t
(** With the map at that scale, as {!Picture.View.scaled}. *)

val draw : t -> Picture.Canvas.t
(** The whole screen. It is drawn over by the next. *)
