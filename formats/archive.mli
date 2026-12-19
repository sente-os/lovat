(** The game's archive, [WARGAME.DIR]: folders of files in one file. *)

type t

type error =
  | Damaged of Input.error
  | Unknown_entry of { at : int; kind : int }
      (** An entry that is neither a file, a folder nor a folder's end. *)

val error_to_string : error -> string
val of_string : string -> (t, error) result

val find : t -> string -> string option
(** [find t path] is the file at [path], as [DATOS/MISIONES/MAPA0000.VOL],
    whatever the case of its letters. *)

val paths : t -> string list
(** Every file's path, in the order of the alphabet. *)
