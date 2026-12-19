(** What the player's men say, and which of their lines is next. *)

type line =
  | Chosen
  | Goes  (** told to walk somewhere *)
  | Does  (** told to do anything else *)
  | Refuses  (** what he can't do *)
  | Hurt
  | Dies

type t
(** Which line each man has come to. *)

val start : t

val next : t -> has:(string -> bool) -> string -> line -> t * string option
(** [next t ~has man line] is the sound of what the man of that name says, as
    [GBMV02], by turns in the original's order. [has] tells which sounds there
    are: [None] where he has none for it. *)
