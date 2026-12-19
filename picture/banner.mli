(** The menus' large letters, a set of pictures each, as [COMANDO.WAD]. *)

type t

val make : Formats.Wad.t -> t
(** What the file has no picture for is left a space. *)

val height : t -> int

val width : t -> string -> int
(** Of words in Latin-1; small letters are shown as capitals. *)

val draw : Canvas.t -> t -> x:int -> y:int -> string -> unit
(** From [x] on, under [y]. *)

val draw_middle : Canvas.t -> t -> x:int -> y:int -> string -> unit
(** With [x] in its middle. *)
