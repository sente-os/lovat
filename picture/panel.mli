(** What lies over the map for the player: along the top the faces of his men,
    each with his health, and down the right side the knapsack of those he
    leads. *)

type face = {
  portrait : Formats.Sprite.t;
  health : float;  (** what is left of it, from 0 to 1 *)
  led : bool;
}

type item = {
  button : Formats.Sprite.t;
  outline : Formats.Sprite.t option;  (** over the button of a chosen one *)
  chosen : bool;
}

type t

val make :
  frame:Formats.Sprite.t ->
  blood:Formats.Sprite.t ->
  width:int ->
  height:int ->
  face list ->
  item list ->
  t
(** For a picture of that size. [frame] holds a face and, right of it, the tube
    that [blood] fills. Items that don't fit under each other go on in another
    column, left of the first. *)

val draw : t -> Canvas.t -> unit

type part =
  | Face of int  (** by its place in the list, from 0 *)
  | Item of int  (** so too *)

val at : t -> x:int -> y:int -> part option
(** What a click there is on: [None], the map. *)
