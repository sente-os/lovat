(** A mission's map, [MAPA0000.VOL]: its volumes, as houses and trees, and the
    tiles that show each. *)

type tile = {
  x : int;  (** where it is on the map's picture, as [y] is *)
  y : int;
  width : int;
  height : int;
  from_x : int;  (** where in its picture it begins, as [from_y] is *)
  from_y : int;
  picture : string;
  mirrored : bool;  (** left for right *)
  flipped : bool;  (** top for bottom *)
  light : bool;
  hidden : bool;
      (** shown once its volume has changed: its picture's name begins with
          ["-"], in the pictures too *)
}

type outline =
  | Round of int  (** its radius *)
  | Corners of (int * int) list  (** each from the volume's middle *)

type volume = {
  name : string;
  x : int;  (** its middle's place on the ground, as [y] is *)
  y : int;
      (** how far its middle is down the ground, which the map's picture shows
          from above and the front, so foreshortened *)
  bottom : int;  (** its lowest point's height above the ground *)
  height : int;  (** from its lowest point to its highest *)
  outline : outline;  (** where it stands on the ground *)
  tiles : tile list;
}

type t = {
  width : int;  (** the map's picture's, in pixels, as [height] is *)
  height : int;
  volumes : volume list;  (** in the file's order *)
}

type error = Bad_line of { line : int; text : string } | No_size

val error_to_string : error -> string
val of_string : string -> (t, error) result

type one_tile = {
  x : int;  (** where it is on the map's picture *)
  y : int;
  mirrored : bool;  (** what it becomes is shown left for right *)
}

type swap = {
  volume : string;
  pictures : (string * string option) list;
      (** each picture to take away, and what to show in its place, if anything
      *)
  only : one_tile option;  (** that tile alone, where one is named *)
}

val swap : t -> swap list -> t
(** The map once those have changed, as a house when it is a ruin: what was
    hidden in those volumes shows. *)

val lower : t -> string list -> by:int -> t
(** The map once the volumes of those names are shown so many pixels lower, as a
    ship that sinks; the water behind it reaches as much further down. *)

val hides : volume -> Place.t -> bool
(** Whether the volume is drawn over whoever stands at that place: they are
    behind it, or under it, as under a bridge. *)
