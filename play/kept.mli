(** Games that are kept to be gone on with: each a file beside the settings, the
    first line of which says which mission it is, and what the player called it.
*)

type slot = Quick | Together  (** a game with others *) | Slot of int

type t = {
  mission : int;
  name : string;
  rest : Form.value;  (** how the mission stands *)
}

val to_string : t -> string

val of_string : string -> t option
(** [None] for a file that is damaged, or of a later version that this one can't
    read. *)

val save : folder:string -> slot -> t -> (unit, string) result
val load : folder:string -> slot -> (t, string) result

val name : folder:string -> slot -> string option
(** What it is called, if there is one. It reads only so much. *)
