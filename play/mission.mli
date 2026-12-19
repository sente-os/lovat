(** A mission's script, [MAPA0000.MIS]: who and what is in it, where, and the
    ways they walk. *)

type gait = Walking | Running | Crawling
type weapon = Rifle | Pistol | Machine_gun | Nest  (** a gun that stands *)

type seat = {
  ahead : float;  (** of the vehicle's middle *)
  aside : float;
  out : float;  (** the way one gets out, in degrees from ahead *)
}

(** What a vehicle takes up of the ground, from its middle. *)
type outline =
  | Round of float  (** that far each way *)
  | Box of { ahead : float; behind : float; aside : float }

type drive =
  | Rowed  (** on water *)
  | Driven of { reverses : float }
      (** on land, and backwards to what is more than so many degrees off *)

type vehicle = {
  drive : drive;
  speed : float;
  fast : float;  (** after a double click *)
  outline : outline;
  covered : bool;  (** whoever is in it is not seen *)
  crushes : int option;  (** the harm it does to whom it runs over *)
  explodes : explosion option;  (** [None], where nothing harms it *)
  seats : seat list;  (** the first is the driver's *)
  called : string;  (** the key of its name, as [0CAM] *)
}

and explosion = {
  shots : int;  (** that set it off; one blast does *)
  burning : int;  (** for so many ticks after *)
  reach : float;
  harm : int;
}

type role =
  | Commando  (** whom the player leads *)
  | Soldier of {
      temper : Mind.temper;
      leaves : bool;  (** his round, to see what he heard *)
      weapon : weapon;
      patrol : string option;  (** its name, where he walks in one *)
    }
  | Barrel  (** which explodes *)
  | Station of {
      radius : float;  (** of its explosion *)
      damage : int;
      lasts : int;  (** ticks *)
      ruin : Formats.Volumes.swap list;  (** what the map becomes *)
    }  (** a building to blow up, which only an explosion does *)
  | Vehicle of vehicle
  | House of {
      hides : bool;
          (** the player's men can hide in it, as in no barracks or prison *)
      building : string option;
          (** the thing it is the door of: with that, it blows up *)
      box : int * int * int * int;
          (** where a click is on it, on the map's picture: left and top, from
              its own place, width and height *)
    }  (** known by its door, which the map shows *)
  | Decoy  (** the player's, which draws soldiers by its sound *)
  | Scenery

type one = {
  name : string;  (** as [COMANDO], in capitals; [""] where he has none *)
  animation : string;  (** as [ALEMAN2]; [""] where the map shows it *)
  role : role;
  gait : gait;
      (** how one moves; [Crawling], one lies on the ground when still *)
  run : float;  (** how fast one runs *)
  walk : Walk.t;
  watch : Watch.t option;  (** the eyes of one who looks for commandos *)
  holds : one list;  (** what he has with him, or who is in it *)
}

val ours : one -> bool
(** A commando. *)

type item = {
  kind : string;  (** as [IT_PISTOLA], in capitals *)
  at_hand : bool;
      (** to be used now, not only once another has been, as a decoy's switch *)
}

type notebook = {
  picture : string;  (** its file, as [LIBR0000.RLE] *)
  scale : float;  (** how large the map is on it *)
  x : float;  (** where the map's top left corner is on it *)
  y : float;
}

type t = {
  ones : one list;
  objectives : string list;  (** the names of what is to be blown up *)
  knapsacks : (string * item list) list;
      (** what each of the player's men carries, by his name, in the order he is
          shown in *)
  notebook : notebook option;
  briefing : string option;  (** the file of its words, as [MB00.STR] *)
  tips : string option;  (** that of the named parts of its map *)
  volumes : string option;  (** the file of its map, if it names one *)
  sectors : string option;  (** that of its ground *)
  pictures : string option;  (** that of its map's pictures, less [.WAD] *)
  intro : string option;  (** that of its briefing *)
  start : (int * int) option;
      (** where on the map's picture the player looks first *)
}

val empty : t
(** Nobody, and nothing to do. *)

type error =
  | Bad_script of { file : string; error : Formats.Script.error }
  | Not_a_mission
  | No_macro of string

val error_to_string : error -> string

val of_string : macro:(string -> string option) -> string -> (t, error) result
(** [macro "BAP2"] is the text of [BAP2.MAC], which says what many of the
    mission's things have in common. *)
