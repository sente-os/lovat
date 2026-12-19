(** What is kept from one run to the next: the player's choices, how far they
    have come and what they have earned. *)

type t = {
  volume : int;  (** from 0 to {!loudest} *)
  halts : bool;  (** a man who is called to stop does *)
  speaks : bool;  (** the men answer *)
  warns : bool;  (** a man's face flashes when he is seen *)
  ambient : bool;  (** birds, wind and water are heard *)
  player : string;  (** what the others see, in a game together *)
  server : string;  (** its host's address, as it was last written *)
  merits : (int * int) list;
      (** the missions that were won, each with the best it earned *)
}

val usual : t
val loudest : int
val of_string : string -> t

val to_string : t -> string
(** A line for each. {!of_string} takes what it can't read as {!usual}. *)

val equal : t -> t -> bool
val won : t -> mission:int -> merit:int -> t

val reached : t -> int list
(** The missions that may be played: those that were won, and the next of each,
    but one that asks for a higher {!rank}. *)

val merit : t -> int
(** All of it. *)

val rank : t -> int
(** What it makes of the player, from 0 to 10. *)

val arrived : t -> mission:int -> merit:int -> t
(** With every mission before that one won, and so much merit earned by them, or
    more if there was more. A merit higher than they can give is cut to it. *)

val folder : home:string -> string
(** Where the system keeps settings, in a folder of the game's own. *)

val load : folder:string -> t
(** {!usual}, where there are none yet. *)

val save : folder:string -> t -> (unit, string) result
(** Makes the folder where it is missing. *)

val write : string -> string -> (unit, string) result
(** [write path text] makes or replaces that file, whole or not at all, and its
    folder where it is missing. *)
