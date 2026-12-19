(** A mission's script, [MAPA0000.MIS]: who and what is in it, where, and the
    ways they walk. *)

type gait = Walking | Running | Crawling

type one = {
  animation : string;  (** as [ALEMAN2] *)
  ours : bool;  (** a commando, whom the player leads *)
  gait : gait;
      (** how one moves; [Crawling], one lies on the ground when still *)
  run : float;  (** how fast one runs *)
  walk : Walk.t;
  watch : Watch.t option;  (** the eyes of one who looks for commandos *)
}

type error =
  | Bad_script of { file : string; error : Formats.Script.error }
  | Not_a_mission
  | No_macro of string

val error_to_string : error -> string

val of_string :
  macro:(string -> string option) -> string -> (one list, error) result
(** [macro "BAP2"] is the text of [BAP2.MAC], which says what many of the
    mission's things have in common. *)
