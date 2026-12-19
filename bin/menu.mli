(** The original's menus: what can be played, kept, changed and left. *)

type slot = Quick | Slot of int  (** from 0, below {!slots} *)

val slots : int

type request =
  | Play of int  (** that mission, from its briefing on *)
  | Resume  (** the mission that is held meanwhile *)
  | Again  (** that mission from its beginning *)
  | Save of { slot : int; name : string }
  | Load of slot
  | Watch of string  (** as [TUT_1.AVI] *)
  | Credits
  | Quit

type art
(** The menus' pictures, letters and words. *)

val canvas_of : Formats.Sprite.t -> Picture.Canvas.t
val art : Files.t -> (art, string) result

type t

val make :
  art -> Play.Settings.t -> playing:bool -> saved:(slot -> string option) -> t
(** The main menu. [playing], where a mission is held meanwhile; [saved] says
    what a kept game was called, where there is one. *)

val settings : t -> Play.Settings.t
(** As the player has changed them. *)

val after : Window.input -> t -> t * request option

val draw : t -> Picture.Canvas.t
(** The whole window. *)

val words : art -> string -> string
(** The game's own words of that key. *)

val title : art -> Picture.Canvas.t -> x:int -> y:int -> string -> unit
(** In the largest letters, [x] in their middle. *)

val line : art -> Picture.Canvas.t -> x:int -> y:int -> string -> unit
(** In the letters of a line that is not chosen. *)

val lay_behind : art -> Picture.Canvas.t -> unit
(** The menus' own picture, over all of it. *)
