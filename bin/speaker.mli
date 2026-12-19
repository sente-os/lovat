(** What is heard: the mission's sounds, each as loud as it is near to what is
    shown, the music and what is read aloud. *)

type t

val open_ : Files.t -> volume:float -> t
(** Where the computer can't play sound, or a file can't be read, says so once
    and is silent. *)

val close : t -> unit

val say : t -> (string * Play.Voice.line) list -> unit
(** The first of these that can be said: no man speaks while another does, and
    only one who dies breaks off what he was saying himself. *)

val play : t -> Play.World.cue list -> x:int -> y:int -> width:int -> unit
(** Heard from the middle of the view, which is at [x], [y] on the map's picture
    and [width] wide. *)

val siren : t -> float option -> unit
(** Sounds so loud, or no longer. *)

val volume : t -> float -> unit
(** From 0 to 1, for everything. *)

val music : t -> string option -> unit
(** Plays the game's file at that path once, in place of what it last played. *)

val musical : t -> bool
(** The music is not over. *)

val tell : t -> string option -> unit
(** The same, for what is read aloud. *)

val tell_bytes : t -> string option -> unit
(** Of a WAV file that is in no file of its own, as a film's. *)

val telling : t -> bool
