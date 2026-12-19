(** The original's menus: what can be played, kept, changed and left. *)

val slots : int
(** How many the player can name. *)

type request =
  | Play of int  (** that mission, from its briefing on *)
  | Resume  (** the mission that is held meanwhile *)
  | Again  (** that mission from its beginning *)
  | Save of { slot : int; name : string }
  | Load of Play.Kept.slot
  | Watch of string  (** as [TUT_1.AVI] *)
  | Credits
  | Become of Play.Users.t  (** who plays from now on *)
  | Host  (** a game together, as the settings' player *)
  | Visit  (** the one at the settings' address *)
  | Quit

type art
(** The menus' pictures, letters and words. *)

val canvas_of : Formats.Sprite.t -> Picture.Canvas.t
val art : Files.t -> (art, string) result
val look : art -> Choices.look

type t

val make :
  art ->
  Play.Settings.t ->
  user:Play.Users.t ->
  known:(Play.Users.t -> bool) ->
  playing:bool ->
  saved:(Play.Kept.slot -> string option) ->
  t
(** The main menu. [user] plays, and [known] says who has before; [playing],
    where a mission is held meanwhile; [saved] says what a kept game was called,
    where there is one. *)

val settings : t -> Play.Settings.t
(** As the player has changed them. *)

val after : Window.input -> t -> t * request option

val draw : t -> Picture.Canvas.t
(** The whole window. *)

val words : art -> string -> string
(** The game's own words of that key. *)

val sentences : art -> string -> string list
(** The same, a line for each of theirs. *)

val mission_name : art -> int -> string

val title : art -> Picture.Canvas.t -> x:int -> y:int -> string -> unit
(** In the largest letters, [x] in their middle. *)

val line : art -> Picture.Canvas.t -> x:int -> y:int -> string -> unit
(** In the letters of a line that is not chosen. *)

val lay_behind : art -> Picture.Canvas.t -> unit
(** The menus' own picture, over all of it. *)
