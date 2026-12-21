(** An order of the player's, as a thing that can be sent to another computer
    and carried out there. *)

type deed =
  | Take of string option  (** in hand, or nothing *)
  | Lie_down
  | Stand_up
  | Use of { on : int; run : bool }
  | Throw of Formats.Place.t
  | Collect of { from : int; run : bool }
  | Embark of { vehicle : int; run : bool }
  | Enter of { house : int; run : bool }
  | Work of { on : int; run : bool }
  | Climb of { walls : Ground.wall list; run : bool }
  | Fire of Formats.Place.t

type t =
  | Go of {
      who : int list;
      run : bool;
      water : Formats.Place.t option;
      places : Formats.Place.t list;
    }
  | Does of { who : int; deed : deed }

val who : t -> int list
(** Those who are told. *)

val carry_out : World.t -> t -> World.t
(** Each as the function of {!World} of that name. *)

val form : t Form.t
