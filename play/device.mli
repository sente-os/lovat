(** What stands in a mission and does something when it is worked, hit, or told
    by an event. *)

type part = float * float
(** The part of the ground that holds this place. *)

type slide = {
  picture : string;  (** of the map *)
  wide : float * float;  (** open, and shut *)
  high : float;
}

type t =
  | Switch of { on : string option; off : string option; begins : bool }
      (** sends one event when it is turned on, and another when off *)
  | Works of string
      (** a lever, a tap or a valve, which turns the thing of that name *)
  | Telephone of string  (** which makes that one ring *)
  | Barrier of {
      control : Formats.Place.t option;  (** from where its keeper works it *)
      part : part option;
      twin : string option;
      automatic : bool;  (** it rises when a horn sounds *)
      volume : string option;
    }
  | Crossing of string  (** which shuts that barrier before a train *)
  | Gate of {
      part : part option;
      sends : string option;  (** once it is open *)
      opens : string option;  (** the event that does, or nobody but a man *)
      shuts : string option;
      deadly : bool;  (** to whoever is in it when it shuts *)
      unmasks : bool;  (** the spy who opens it *)
      slides : bool;
    }
  | Lock of { part : part option; panels : string list }
      (** a ship lock's gates, by the control that works them *)
  | Bridge of {
      part : part option;
      out : Formats.Place.t;
      down : Formats.Place.t;
      speed : float;
    }
  | Petrol of {
      part : part option;
      flames : (float * float) list;  (** each from its middle *)
      sends : string option;
    }  (** a pool, once its tap is open *)
  | Hollow of { sends : string option; change : Formats.Volumes.swap option }
      (** breaks in a blast, the nearest alone of those it reaches *)
  | Mine
  | Ladder of { bottom : Formats.Place.t; top : Formats.Place.t; hangs : bool }
  | Relay of { to_ : string; reach : float }
      (** hands on to another what hits it *)
  | Cell of { gate : string; entry : Formats.Place.t; inside : Formats.Place.t }
      (** an open prison *)
  | Panel  (** of a lock's gates *)

val of_script : Formats.Script.t list -> t option

val slide : Formats.Script.t list -> slide option
(** How it is drawn, where the map's pictures show it as wide as it is shut. *)

val part_of : t -> part option
(** The ground that can be walked on only while it is open. *)

val takes : t -> int
(** For how many ticks it opens or shuts. *)
