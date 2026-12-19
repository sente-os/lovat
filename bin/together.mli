(** A game together: where its players meet, choose a mission and who leads
    whom, and the mission as each of them sees it. *)

type t

val host : Files.t -> Menu.art -> name:string -> (t, string) result

val visit : Files.t -> Menu.art -> name:string -> string -> (t, string) result
(** The one at that address. *)

type event =
  | Stays
  | Left of string list  (** why, if the player did not ask for it *)

val after :
  float ->
  Window.input ->
  settings:Play.Settings.t ->
  folder:string ->
  t ->
  t * event
(** That many seconds later. [folder] is where the host's kept game is. *)

val heard : t -> Screen.t option
(** The mission, where one is played. *)

val draw : t -> Picture.Canvas.t
val close : t -> unit
