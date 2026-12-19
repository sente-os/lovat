(** What is shown and said before a mission, [BRIE0001.SCR]: steps one after
    another, some of which wait for what an earlier one began. *)

type place =
  | Of of string  (** where the one of that name is *)
  | At of int * int  (** on the map *)

type pace = { most : float; gains : float }
(** How fast it goes at most, and how much faster each tick: the map's pixels,
    or parts of a scale, in a tick. *)

type act =
  | Film of string  (** as [H_NORU.AVI] *)
  | Film_over  (** wait for it, as the other [_over]s *)
  | Fade_out
  | Picture of string  (** comes up over what was there, as [BR01_01.BMP] *)
  | Fade_over
  | Music of string  (** as [MBR01.WAV] *)
  | Tell of { wave : string; words : string option }
  | Told_over
  | Map_shown of bool
  | Look_at of place
  | Go_to of place * pace
  | Go_over
  | Scale of float
  | Scale_to of float * pace
  | Scale_over
  | Break  (** where one who skips comes to *)

type step = {
  wait : int;  (** for so many ticks before it *)
  act : act;
  stay : int;  (** for so many after it is done, for who waits for it *)
}

val of_string : string -> step list
(** A line that is none of these is left out, as the original does. *)
