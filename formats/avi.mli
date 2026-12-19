(** A film, [.AVI]: its pictures, and all of its sound. *)

type t = {
  width : int;
  height : int;
  each : float;  (** for how many seconds a picture is shown *)
  pictures : string array;  (** packed, as {!Cinepak} reads them *)
  sound : string option;  (** as the bytes of a WAV file *)
}

type error =
  | Damaged of Input.error
  | Not_a_film
  | Packed_another_way of string  (** not as Cinepak is *)

val error_to_string : error -> string
val of_string : string -> (t, error) result
