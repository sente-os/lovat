(** A mission of the original's, read from its folder, and everyone in it. *)

type t

val load : Files.t -> mission:int -> (t, string) result

val again : t -> t
(** The mission from its beginning. *)

val width : t -> int
val height : t -> int

val intro : t -> string option
(** The file of its briefing. *)

val place_of : t -> string -> (int * int) option
(** Where on the map's picture the first one of that name is. *)

val start : t -> int * int
(** Where on the map's picture the player looks first: where the mission's
    script says, or at their first commando. *)

val after : float -> t -> t
(** [after seconds t] is the mission that much later. *)

val ticks_in_a_second : float
(** Of the original's. *)

(** {1 With other players} *)

val share : t -> mine:int list -> t
(** The player leads [mine] alone, and their orders wait to be {!asked} for. A
    man they wanted is led as soon as he is theirs. *)

val is_shared : t -> bool

val asked : t -> t * Play.Command.t list * int option
(** The orders since it was last called; and a man the player has clicked on who
    is not among theirs. *)

val goes_on :
  t ->
  seconds:float ->
  world:Play.World.t ->
  cues:Play.World.cue list ->
  said:(int * Play.Voice.line) list ->
  t
(** {!after}, where somebody else says how the world is now. *)

val start_world : t -> Play.World.t
(** As the mission begins. *)

val men_to_lead : t -> (int * string) list
(** The player's men by their numbers, each with what he is called: neither dead
    ones nor those who are to be freed. *)

(** {1 A kept game} *)

val write : t -> Play.Form.value
(** How it stands, to be kept. *)

val read : Play.Form.value -> t -> t option
(** The same mission, as it stood when it was kept. *)

val prefer : t -> halts:bool -> warns:bool -> t
(** The player's preferences: whether his men stand still when a soldier tells
    them to halt, and whether the face flashes of one who is hurt or held at
    gunpoint. *)

val outcome : t -> Play.World.outcome option

val why : t -> string list
(** Why it was lost, in the game's own words, line by line. *)

val words : t -> string -> string option
(** The game's own, of that key. *)

val merit : t -> int
(** As {!Play.World.merit}. *)

val cues : t -> Play.World.cue list
(** What is heard, as {!Play.World.cues}. *)

val siren : t -> float option
(** As {!Play.World.siren}. *)

val said : t -> (string * Play.Voice.line) list
(** What the player's men say in that time, each by his name: those who were
    chosen, and as {!Play.World.said}. *)

val lead : t -> int -> t
(** [lead t n] is [t] with the player leading the commando of key [n] alone, as
    the original has them: 1 the Green Beret, 2 the Sniper, 3 the Marine, 4 the
    Sapper, 5 the Driver, 6 the Spy, 7 a guest. Nobody, for [lead t 0]; as it
    was, where he is not there. *)

val desk : t -> Desk.t

val panel :
  t ->
  notebook:float ->
  seen:int * int * int * int ->
  width:int ->
  height:int ->
  side:Picture.Panel.side ->
  Picture.Panel.t
(** What lies over and round the map on a screen of that size, with so much of
    the [notebook] out, and that part of the map, its left, its top, its width
    and its height, in view. *)

val click_panel : t -> too:bool -> Picture.Panel.part -> t
(** On a face, that commando is led alone, or no longer if he was; [too],
    besides the others. On a thing, it is taken in hand, or put away if it was.
    On the eye, the next click on a guard is {!show_view}; on the camera, the
    next on anybody is {!follow}. *)

val reaching : t -> bool
(** The eye, the camera or the question mark is in hand. *)

val give_up : t -> t
(** It is put back. *)

val asking : t -> bool
(** It is the question mark. *)

val take : t -> string list -> t
(** The first of those things, as [IT_PISTOLA], that all of those who are led
    have, as a click on it in the panel. *)

val put_away : t -> t
(** What those who are led have in hand or carry. *)

val lead_within : t -> left:int -> top:int -> right:int -> bottom:int -> t
(** Those who stand in that part of the map's picture. *)

val click : t -> x:int -> y:int -> double:bool -> too:bool -> t
(** On the map's picture: on what the thing in hand is for, it is used; on a
    commando, he is led as by {!click_panel}; on a boat, those who are led get
    in; on the ground, they walk there, and run if it is [double]. With a gun in
    hand nobody walks. *)

val led_alone : t -> (int * int) option
(** Where on the map's picture the man is, where one alone is led. *)

val follow : t -> x:int -> y:int -> t
(** Whoever is there, the view goes with; with nobody, where there is none. *)

val stop_following : t -> t

val follows : t -> int option
(** Who it is, for {!following}. *)

val following : t -> int option -> t

val followed : t -> (int * int) option
(** Where on the map's picture he is now. *)

val name_at : t -> x:int -> y:int -> string option
(** What the game calls who or what is there. *)

val name_on_panel : t -> Picture.Panel.part -> string option

val pointer : t -> x:int -> y:int -> (Formats.Sprite.t * int * int) option
(** What to show for the mouse at that place of the map's picture, by what a
    click there would do, and how far into it, across and down, it points. *)

val arrow : t -> (Formats.Sprite.t * int * int) option
(** The plain one, for where the map is not. *)

val show_view : t -> x:int -> y:int -> t
(** On the map's picture: on a guard, what he sees is shown, or no longer if it
    was. On the ground, a mark is left, and the view of the first whose eye
    passes over it is shown then. The view of whoever holds a man of the
    player's at gunpoint is shown unasked. *)

val show_no_view : t -> t
(** Nor the mark. *)

val view_of : t -> int -> t
(** What guard [n] sees is shown, as the script counts them from 1. *)

val lie_down : t -> t
(** Those who are led, as {!stand_up}. *)

val stand_up : t -> t

val draw : t -> Picture.Canvas.t -> x:int -> y:int -> unit
(** As {!Picture.Scene.draw}, with a ring round whoever is led, and the ground
    that the guard whose view is shown sees: green, and fainter where he would
    miss one who lies down; red while he watches someone. *)
