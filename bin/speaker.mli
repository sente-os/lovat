(** The mission's sounds, each as loud as it is near to what is shown. *)

type t

val open_ : Formats.Archive.t -> t
(** Where the computer can't play sound, or a file can't be read, says so once
    and is silent. *)

val close : t -> unit

val play : t -> Play.World.cue list -> x:int -> y:int -> width:int -> unit
(** Heard from the middle of the view, which is at [x], [y] on the map's picture
    and [width] wide. *)
