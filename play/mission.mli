(** A mission's script, [MAPA0000.MIS]: who and what is in it, where, and the
    ways they walk. *)

type gait = Walking | Running | Crawling

type weapon =
  | Rifle
  | Pistol
  | Machine_gun
  | Nest  (** a gun that stands *)
  | Bunker of { far : float }
      (** one in a building, which nothing else hurts *)
  | Turret  (** that of the vehicle he is in *)
  | Nothing

type seat = {
  ahead : float;  (** of the vehicle's middle *)
  aside : float;
  out : float;  (** the way one gets out, in degrees from ahead *)
}

(** What a vehicle takes up of the ground, from its middle. *)
type outline =
  | Round of float  (** that far each way *)
  | Box of { ahead : float; behind : float; aside : float }

(** Which explosion harms: that of a bomb, of a barrel or a grenade, of a tank's
    shell, of a vehicle or of a building. *)
type blast = By_bomb | By_little | By_shell | By_vehicle | By_house

type drive =
  | Rowed  (** on water *)
  | Driven of { reverses : float }
      (** on land, and backwards to what is more than so many degrees off *)
  | Tracked of { reverses : float }  (** as a tank, which turns on the spot *)
  | Motorcycle  (** never backwards *)
  | Launch  (** on water, with an engine *)
  | Submarine
  | Railed of { gains : float }  (** speed, each tick *)
  | Cabin of { ends : Formats.Place.t * Formats.Place.t; after : int }
      (** from one end to the other, so many ticks after one gets in *)
  | Flown of flight  (** by nobody, and only away *)
  | Fixed of { turns : float }
      (** a gun that stands, and turns so many degrees to each side *)

and flight =
  | Straight_up  (** as the autogyro *)
  | Along of {
      run : int;  (** ticks on the ground, until it is at its fastest *)
      fast : float;
      climb : float;  (** what its climb gains, each tick *)
      highest : float;
      no_further : float;  (** than that x *)
    }  (** as an aeroplane *)

type shot =
  | Bullets of { count : int; arc : float }
      (** across so many degrees to each side *)
  | Shell
  | Torpedo

type fitting = {
  looks : string;
  pose : string option;
  off : Formats.Place.t;  (** from its middle *)
  shadow : bool;  (** which stays on the ground *)
}
(** A picture of its own that goes with a vehicle: an airscrew, or a torpedo
    that is still aboard. *)

type turret = {
  shot : shot;
  rests : int;  (** ticks, between two shots or bursts *)
  nearest : float;
  farthest : float;
  looks : string;  (** its pictures; [""] where the vehicle's show it *)
  ahead : float;  (** of the vehicle's middle *)
  above : float;  (** its foot *)
  stops : bool;  (** the vehicle, to shoot *)
}
(** The gun of a vehicle. *)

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
  needs : string option;  (** the skill to drive it; [None], nobody can *)
  turret : turret option;
  shares : bool;  (** what hits it, among those in it *)
  fittings : fitting list;
}

and explosion = {
  shots : int option;  (** that set it off; [None], none do *)
  falls_to : blast list;  (** one of which does *)
  burning : int;  (** for so many ticks after *)
  reach : float;
  harm : int;
}

type content =
  | Rounds of { weapon : string;  (** as [IT_MIRILLA] *) count : int }
      (** for one of the men's weapons, and the weapon itself *)
  | Bombs  (** those it holds *)

(** What lies about, to be taken or trodden on. *)
type thing =
  | Bomb of { fuse : int option }
      (** in ticks; without one it waits to be set off from afar *)
  | Trap
  | Uniform
  | Box of content

(** What a building covers of the ground. *)
type shape =
  | Ring of float  (** its radius *)
  | Walls of (float * float) list list
      (** rings of corners, each from its own place *)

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
      shape : shape;
      radius : float;  (** of its explosion *)
      damage : int;
      lasts : int;  (** ticks *)
      ruin : Formats.Volumes.swap list;  (** what the map becomes *)
      falls_to : blast list;
      blast : blast;  (** what its own is *)
      sends : string option;  (** as it goes *)
      after : string option;  (** and once it has gone *)
      relays : string option;  (** to whom it hands on what hits it *)
    }  (** a building to blow up, which only an explosion does *)
  | Vehicle of vehicle
  | House of {
      hides : bool;
          (** the player's men can hide in it, as in no barracks or prison *)
      jail : bool;
      reserve : int;  (** the soldiers in it, to make good those lost *)
      building : string option;
          (** the thing it is the door of: with that, it blows up *)
      box : int * int * int * int;
          (** where a click is on it, on the map's picture: left and top, from
              its own place, width and height *)
    }  (** known by its door, which the map shows *)
  | Decoy  (** the player's, which draws soldiers by its sound *)
  | Thing of thing
  | Dog of { master : string option; barks : bool  (** and no more *) }
  | Device of {
      does : Device.t;
      explodes : explosion option;
      slide : Device.slide option;
    }
  | Wagon of { behind : string; by : float; damage : int }
      (** so far from the middle of what draws it, and what it does to whom it
          runs over *)
  | Scenery

type disguise = {
  look : string;  (** his pictures in it, as [ESPIAA] *)
  begins : bool;  (** the mission in it *)
}

(** What some do besides. *)
type job =
  | Engineer of {
      spot : Formats.Place.t;  (** to where he runs when alarmed *)
      switch : string;  (** which he throws there *)
      calls : string;  (** the event that alarms the others *)
      off : string option;  (** the event after which he need not *)
    }
  | Keeper of { barriers : string list; control : string option }
  | Answers_telephone of { waits : int }
  | Follows of { whom : string; behind : float; slack : float }
  | Listens of string  (** a house that sends this event for a noise *)
  | Crew  (** a boat that is its own gunner *)

type duty = {
  inside : string option;  (** that house or vehicle *)
  wakes : string list;  (** the events that call him out of it *)
  ways : Route.t list;  (** he leaves his round for the one an event names *)
  column : int;  (** his place in his patrol *)
  remade : bool;  (** once his whole patrol is dead, from the reserve *)
}
(** Where one begins, and what events do to him. *)

val at_large : duty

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
  rounds : (string * int) list;
      (** how often his weapons can shoot, by their names, as [IT_MIRILLA] *)
  disguise : disguise option;  (** of one who can wear a uniform *)
  skills : string list;  (** what he can drive, as [TIERRA] *)
  duty : duty;
  captive : bool;  (** to be freed before the player can lead him *)
  job : job option;
  tip : string option;  (** the key of its name, as [1OIL] *)
  picked : (int * int * int * int) option;
      (** where a click is on it, as a house's [box] *)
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

type alarm = { zone : string; event : string; blasts : bool }
(** A noise in a part of the map, or an explosion there, sends an event. *)

type trip = {
  at : float * float;  (** on or near it *)
  called : string;
  whom : string list;  (** none: everybody *)
  event : string;
  one_way : bool;
  its_own : bool;  (** it happens to who crossed, and to nobody else *)
}
(** A side between two sectors that sends an event when it is crossed. *)

type escape = { vehicle : string; point : (float * float) option }

type t = {
  number : int;  (** of the rules it has of its own *)
  ones : one list;
  objectives : string list;  (** the names of what is to be blown up *)
  escape : escape option;
  point : (float * float) option;  (** the end of a training mission *)
  par : int;  (** in ticks, for the best mark *)
  alarms : alarm list;
  trips : trip list;
  strong : string list;  (** the buildings that only a bomb brings down *)
  sparks : string list;
      (** the parts of the map along which sparks run, while they have current
      *)
  pale : bool;  (** its ground is, so what a guard sees is in orange *)
  falls : Formats.Volumes.swap list;
      (** what falls besides the houses of the map, and what it becomes *)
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
