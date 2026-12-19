(** A mission of the original's, read from its folder, and everyone in it. *)

type t

val load :
  folder:string -> mission:int -> (t * Formats.Archive.t, string) result
(** And the game's archive, for its sounds. *)

val again : t -> t
(** The mission from its beginning. *)

val width : t -> int
val height : t -> int

val start : t -> int * int
(** Where on the map's picture the player's first commando stands; its middle,
    where there is none. *)

val after : float -> t -> t
(** [after seconds t] is the mission that much later. *)

val outcome : t -> Play.World.outcome option

val cues : t -> Play.World.cue list
(** What is heard, as {!Play.World.cues}. *)

val lead : t -> int -> t
(** [lead t n] is [t] with the player leading commando [n] alone, as the panel
    shows them, from 1; [lead t 0], with nobody led. *)

val panel : t -> width:int -> height:int -> Picture.Panel.t
(** What lies over a view of the map of that size. *)

val click_panel : t -> Picture.Panel.part -> t
(** On a face, that commando is led alone, or no longer if he was; on a thing,
    it is taken in hand, or put away if it was. *)

val take : t -> string list -> t
(** The first of those things, as [IT_PISTOLA], that all of those who are led
    have, as a click on it in the panel. *)

val put_away : t -> t
(** What those who are led have in hand or carry. *)

val lead_within : t -> left:int -> top:int -> right:int -> bottom:int -> t
(** Those who stand in that part of the map's picture. *)

val click : t -> x:int -> y:int -> double:bool -> t
(** On the map's picture: on what the thing in hand is for, it is used; on a
    commando, he is led, or no longer if he was; on a boat, those who are led
    get in; on the ground, they walk there, and run if it is [double]. With a
    gun in hand nobody walks. *)

val pointer : t -> x:int -> y:int -> (Formats.Sprite.t * int * int) option
(** What to show for the mouse at that place of the map's picture, by what a
    click there would do, and how far into it, across and down, it points. *)

val show_view : t -> x:int -> y:int -> t
(** On the map's picture: on a guard, what he sees is shown, or no longer if it
    was; anywhere else, no view is. *)

val view_of : t -> int -> t
(** What guard [n] sees is shown, as the script counts them from 1. *)

val lie_down : t -> t
(** Those who are led, as {!stand_up}. *)

val stand_up : t -> t

val draw : t -> Picture.Canvas.t -> x:int -> y:int -> unit
(** As {!Picture.Scene.draw}, with a ring round whoever is led, and the ground
    that the guard whose view is shown sees: green, and fainter where he would
    miss one who lies down; red while he watches someone. *)
