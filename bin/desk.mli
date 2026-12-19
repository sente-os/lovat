(** The pictures and the words of the player's screen, and what is made of them:
    the panel round the map, the briefing's notes and the pages of help. *)

type t

type man = {
  name : string;
  health : float;  (** what is left of it, from 0 to 1 *)
  alive : bool;
  led : bool;
  flashes : bool;  (** his face has a red edge now *)
  turned : float;  (** from 0, looking away, to 1, at the player *)
  things : string list;  (** what he has at hand *)
  counts : (string * int) list;  (** how many of each, of what can run out *)
}

val load :
  file:(string -> (string, string) result) ->
  Play.Mission.t ->
  (t, string) result
(** Those the mission's men need. [file] reads one of the game's files. A thing
    the player's men carry whose picture is not known is left out, and said; so
    are the notebook, the notes and the help where their files are missing. *)

type hand =
  | Tool of string  (** what is in hand, as [IT_PISTOLA] *)
  | Looking  (** the eye *)
  | Filming  (** the camera *)
  | Asking  (** the question mark *)

type notebook = {
  shown : float;  (** {!Picture.Notebook.shown} *)
  ours : (int * int) list;  (** where the player's men are, on the map *)
  theirs : (int * int) list;
  goals : (int * int) list;
  seen : int * int * int * int;
      (** what the player looks at, on the map: its left, its top, its width and
          its height *)
}

val panel :
  t ->
  Play.Mission.t ->
  men:man list ->
  hand:hand option ->
  notebook:notebook ->
  width:int ->
  height:int ->
  side:Picture.Panel.side ->
  Picture.Panel.t
(** Its faces are the mission's knapsacks' men, in their order; its items,
    {!items}. What is in hand is shown pressed. *)

val items : t -> Play.Mission.t -> men:man list -> string list
(** What all of those who are led have at hand and has a picture, in the order
    the panel has it. *)

val page_size : t -> (int * int) option
(** The notebook's width and height; [None], where the mission has none. *)

val on_map : t -> int * int -> int * int
(** The place on the map of one on the notebook's page. *)

val pointer : t -> string -> Formats.Sprite.t option
(** The picture of that name for the mouse, as [C_FACA.RLE]. *)

val following : t -> Formats.Sprite.t option
(** The sign that the view follows somebody. *)

val notes : t -> Picture.Canvas.t option
(** The page of the briefing's notes. *)

val help : t -> int -> Picture.Canvas.t option
(** Page [n] of the game's help; 0 lists them. *)

val text : t -> string -> string option
(** The game's own words of that key. *)

val place_name : t -> x:int -> y:int -> string option
(** Of the part of the map that place is in, if it has one. *)

val item_name : t -> string -> count:int option -> string option

val tell :
  t -> Picture.Canvas.t -> left:int -> right:int -> int * int -> string -> unit
(** Words in a small box by a place, within those sides. *)
