(** Parts of a map with a name, [.TIP]. *)

type tip = {
  x : int;  (** its left side, on the map's picture *)
  y : int;  (** its top *)
  width : int;
  height : int;
  key : string;  (** its name's, in {!Texts} *)
}

val of_string : string -> tip list
(** A line a part; one that is none is left out. *)
