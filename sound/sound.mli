(** The program's sounds, through SDL2: several at once, each nearer one ear or
    the other. Called from one thread alone. *)

type t
type error = Sdl of string  (** what SDL2 says *)

val error_to_string : error -> string

val open_ : unit -> (t, error) result
(** Fails where the computer has nothing to play sound with. *)

val close : t -> unit
(** Stops every sound. None of [t]'s is played after it. *)

type sound

val load : t -> string -> (sound, error) result
(** From the bytes of a WAV file. *)

val play : t -> sound -> left:float -> right:float -> unit
(** Once, at that part of its loudness in each ear, from 0 to 1. Where 32 play
    already, not at all. *)

val sounds : t -> sound -> bool
(** It plays now. *)

val stop : t -> sound -> unit
(** Wherever it has come to. *)

val volume : t -> float -> unit
(** How loud all of them are, from 0 to 1, those that play now too. *)

val playing : t -> int
(** How many play now. *)
