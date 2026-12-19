(** How things are written down in a file that is kept, and read again. Each
    thing is a word or a list in brackets, so that a person can read it; and
    each part of a thing has its name, so that a later version, which may have
    other parts, reads the files of this one. *)

type value = Word of string | List of value list

val to_string : value -> string

val of_string : string -> value option
(** [None], if its brackets do not match, or it is more than one thing. *)

type 'a t = { write : 'a -> value; read : value -> 'a option }
(** [read] takes nothing that [write] could not have written. *)

val int : int t
val bool : bool t

val float : float t
(** To the last bit. *)

val word : string t
val option : 'a t -> 'a option t
val list : 'a t -> 'a list t
val pair : 'a t -> 'b t -> ('a * 'b) t
val triple : 'a t -> 'b t -> 'c t -> ('a * 'b * 'c) t

val map : ('a -> 'b) -> ('b -> 'a) -> 'a t -> 'b t
(** [map of_ to_ form] is for what is made [of_] such things. *)

val place : Formats.Place.t t

(** {1 By its parts} *)

type 'whole part

val part :
  string -> 'a t -> ('whole -> 'a) -> ('a -> 'whole -> 'whole) -> 'whole part

val changes : 'whole part list -> from:'whole -> 'whole -> value
(** Those parts that are not as they were in [from]. *)

val changed : 'whole part list -> from:'whole -> value -> 'whole option
(** [from] with those parts. One whose name is not known is left out. *)

val whole : 'whole part list -> usual:'whole -> 'whole t
(** All of it, written as what differs from [usual]. *)
