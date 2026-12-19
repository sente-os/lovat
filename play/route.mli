(** A way through a mission, as its script gives it. *)

type t = {
  called : string;  (** in capitals, as an event is that sends one on it *)
  stops : Walk.stop list;
  ending : Walk.ending;
  speed : float;
}

val of_script : Formats.Script.t list -> t

val follow :
  ?lead:Formats.Place.t list ->
  t ->
  from:Formats.Place.t ->
  angle:float ->
  Walk.t

val form : t Form.t
(** In a kept game. *)
