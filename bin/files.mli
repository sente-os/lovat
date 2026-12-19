(** The files of the player's own copy of the game: its one large archive, and
    the folder that has that and the rest. *)

type t

val open_ : string -> (t, string) result
(** The game's folder. Its files' names may be in any case, as they were copied.
*)

val archive : t -> Formats.Archive.t

val read : t -> string -> (string, string) result
(** [read t "DATOS/MUSICA/MENU.WAV"] is the file at that path, from the archive
    or, where that has none, from the folder. *)

val find : t -> string -> string option
(** The same, where it may be missing. *)
