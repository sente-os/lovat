(** What lies over and round the map for the player, where the original has it:
    the bar with his men's faces and its buttons, the strap down one side, the
    notebook, and the knapsack of those he leads. *)

type button = {
  face : Formats.Sprite.t;
  outline : Formats.Sprite.t option;
      (** the line round it, while the mouse is over it *)
}

type pictures = {
  bar : Formats.Sprite.t * Formats.Sprite.t;  (** from the left *)
  strap : Formats.Sprite.t * Formats.Sprite.t;  (** from the bar down *)
  frame : Formats.Sprite.t;  (** holds a face and, right of it, a tube *)
  blood : Formats.Sprite.t;  (** what fills the tube *)
  lie_down : button;
  stand_up : button;
  help : button;
  camera : button;
  eye : button;
  knapsack : Formats.Sprite.t;
  corner : button;  (** the notebook's folded one *)
}

type face = {
  portrait : Formats.Sprite.t;
  health : float;  (** what is left of it, from 0 to 1 *)
  flashes : bool;  (** it has a red edge *)
}

type item = {
  button : button;
  x : int;  (** from the left of the knapsack at the right *)
  y : int;  (** from its top *)
}

type side = Left | Right

type notebook = {
  page : Formats.Sprite.t;
  shown : float;  (** {!Notebook.shown} *)
  dots : (int * int * int) list;
      (** where on the page, and the colour; one beside it is left out *)
  drawn : (Formats.Sprite.t * int * int) list;
      (** pictures on it, by where their top left corners are *)
  seen : (int * int * int * int) option;
      (** what the player looks at: left, top, right and bottom *)
}

type t

val make :
  pictures ->
  width:int ->
  height:int ->
  side:side ->
  ?notebook:notebook ->
  ?items:item list ->
  face list ->
  t
(** For a screen of that size, with the strap, the notebook and the knapsack at
    that side. There is no knapsack without [items]; a later one lies over an
    earlier. Where the screen is longer than the bar or the strap, they go on.
*)

val room : width:int -> height:int -> side:side -> int * int * int * int
(** What is left for the map: its left, its top, its width and its height. *)

type part =
  | Face of int  (** by its place in the list, from 0 *)
  | Item of int  (** so too *)
  | Lie_down
  | Stand_up
  | Help
  | Camera
  | Eye
  | Corner
  | Page of int * int  (** a place on the notebook's page *)
  | Bare  (** where there is nothing to click on *)

val at : t -> x:int -> y:int -> part option
(** What a click there is on: [None], the map. *)

val draw : t -> ?over:part -> Canvas.t -> unit
(** [over] is where the mouse is. *)
