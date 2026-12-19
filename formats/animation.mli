(** How a person or a thing moves, [ALEMAN2.ANM]: sequences, as walking, each of
    frames, and each frame a picture for every way it can face. *)

type picture = {
  name : string;
  dx : int;  (** its left side from where the thing stands *)
  dy : int;  (** its top from there *)
  mirrored : bool;  (** left for right *)
}

type sequence
type t
type error = Bad_line of { line : int; text : string }

val error_to_string : error -> string
val of_string : string -> (t, error) result

val find : t -> string -> sequence option
(** [find t name] is the sequence of that name, whatever its letters' case. *)

val first : t -> sequence option
(** The file's first. *)

val distance : sequence -> float
(** How far one goes over the whole sequence; zero where it is played in time
    instead. *)

val ticks : sequence -> float
(** How long the whole sequence takes, where it is played in time. *)

val frames : sequence -> int

val picture : sequence -> frame:int -> angle:float -> picture option
(** The picture of that frame, counted round and round, nearest to facing
    [angle]: in degrees, from the right and clockwise on the map. [None] where
    the sequence has no pictures. *)
