(** A mission's ground, [MAPA0000.SEC]: cut into sectors that cover the map
    without overlapping, roofs and the tops of walls among them, each flat,
    level or sloping. *)

type surface = Bare | Shallow  (** water one can stand in *) | Snow | Deep

type sector = {
  corners : int array;
      (** at least three of the ground's points, by their place in its list, in
          order round a shape with no corner pointing in *)
  slope : float * float * float;
      (** [a], [b] and [c], where the height at [x], [y] is
          [(a * x) + (b * y) + c] *)
  surface : surface;
  walkable : bool;  (** whether one can be on it at all: not a rock, say *)
  blind : bool;
      (** whether it stops every look, however low the file says it is: a rock
          or a cliff *)
  climbed : bool;  (** whether a climber gets up and down its sides *)
}

type t = {
  points : (float * float) array;
  sectors : sector array;
  first_above : int;
      (** from this place on they lie over others: bridges and floors *)
  zones : (string * int list) list;
      (** parts of the map, by name in capitals, as the places of sectors *)
  climbed_between : (int * int) list;
      (** sectors with a side in common that a climber gets up and down, though
          neither is {!climbed} *)
}

type error =
  | Ends_early
  | Not_a_number of string
  | Bad_sector of int  (** by its place in the file, from 0 *)

val error_to_string : error -> string
val of_string : string -> (t, error) result
