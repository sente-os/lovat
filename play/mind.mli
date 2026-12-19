(** What a soldier makes of what he sees and hears: whether he goes on with his
    round, holds someone at gunpoint, shoots, or goes to look. *)

type temper =
  | Nervous of int
      (** Shoots once his nervousness is as high as this: it grows with how fast
          those he sees move, and passes with time. *)
  | Patient of { moves : int; approaches : bool }
      (** A patrol's: he shoots once he has seen someone move in that many
          ticks. One who [approaches], the corporal, walks up to him meanwhile,
          and shoots when there. *)
  | At_sight of { settles : int }
      (** A gunner's at his nest: he shoots at whomever he has seen for that
          many ticks, moving or not. *)

type seen = {
  who : int;
  at : Formats.Place.t;
  moved : float;  (** how far in the last tick *)
  wanted : bool;  (** has been shot at, or rides a vehicle *)
}

type senses = {
  at : Formats.Place.t;
  seen : seen list;  (** the player's men *)
  heard : Formats.Place.t option;  (** where a sound came from *)
  decoy : bool;  (** that is the player's decoy *)
  body : Formats.Place.t option;  (** a dead comrade he sees *)
  print : (Formats.Place.t * float) option;
      (** a footprint of theirs that is new to him, and the way it points *)
  hurt : bool;  (** he was hit *)
  way : [ `Going | `There | `Blocked ];  (** where his last {!act} took him *)
}

type shout = Halt | Who_goes_there | Body_found | Alarm

type act =
  | Stop
  | Face of float  (** in degrees, as {!Walk.angle} *)
  | Run_to of Formats.Place.t
  | Walk_to of Formats.Place.t
  | Resume  (** back to where he left his round, and on with it *)
  | Shout of shout
  | Fire_at of int
  | Shoot_decoy of Formats.Place.t  (** the player's decoy that is there *)

type t

val make : temper -> leaves:bool -> t
(** One who [leaves] his round goes to see what he heard; another only looks
    that way. *)

val tick : random:int -> senses -> t -> t * act list
(** A tick later. [random], any number, is this tick's chance. *)

val calm : t -> bool
(** On his round. *)

val holds : t -> int option
(** Whom he has seen and deals with, before he aims and while he does. *)

val aiming_at : t -> int option

val parts : t Form.part list
(** What changes of it in a game, for one that is kept: not his temper. *)
