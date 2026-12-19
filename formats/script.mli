(** The text most of the original's files are in: words, and lists of them
    between brackets. In a list, a word that begins with a full stop names the
    item after it, as [.XYZ [ 267 211 0 ]]. *)

type t = Word of string | List of t list

type error =
  | Unopened of { line : int }  (** A list ends that never began. *)
  | Unclosed  (** The text ends within a list. *)

val error_to_string : error -> string
val of_string : string -> (t list, error) result

val field : t list -> string -> t option
(** [field items "XYZ"] is the item that [.XYZ] names, whatever the case of its
    letters; the first, where there are more. *)

val anywhere : t list -> string -> t option
(** As {!field}, and where [items] has none, in the lists within them. *)

val word : t list -> string -> string option
(** The field, where it is a word. *)

val list : t list -> string -> t list option
(** The field, where it is a list. *)

val number : t list -> string -> float option
(** The field, where it is a number. *)

val place : t list -> string -> Place.t option
(** The field, where it is a list of three numbers. *)
