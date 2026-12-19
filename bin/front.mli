(** The whole game: its menus, its briefings, its films, and the missions in
    between. *)

type t

val make :
  Files.t ->
  folder:string ->
  size:int * int ->
  quick:int option ->
  (t, string) result
(** [folder] is where the settings and the kept games are. Begins with the
    original's opening film and its menu, or with the mission [quick] says. *)

val after : float -> Window.input -> t -> t
val draw : t -> Picture.Canvas.t
val title : t -> string

val left : t -> bool
(** The player has asked to leave. *)

val close : t -> unit
