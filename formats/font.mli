(** The original's letters, [.FNT]. *)

type letter = {
  width : int;
  height : int;
  left : int;  (** where its picture begins, right of where it is put *)
  down : int;  (** and down from there *)
  advance : int;  (** from where it is put to where the next is *)
  solid : int -> int -> int option;
      (** [solid x y] is how much of that pixel is ink, from 0 to 15; [None],
          where nothing is drawn, as outside the picture. *)
}

type t

type error =
  | Damaged of Input.error
  | Bad_letter of char  (** Larger than any letter is. *)

val error_to_string : error -> string
val of_string : string -> (t, error) result

val letter : t -> char -> letter option
(** By its Latin-1 code. A space has no picture to draw, but an advance. *)
