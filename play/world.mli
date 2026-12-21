(** A mission as it goes: who is alive, who looks for whom, and what is shot,
    stabbed, carried or blown up. Everyone in it is known by a number, from 0,
    in the order of the mission's script. *)

type t

val make :
  Ground.t ->
  objectives:string list ->
  ?knapsacks:(string * Mission.item list) list ->
  ?mission:Mission.t ->
  Mission.one list ->
  t
(** [knapsacks], as {!Mission.t}'s: nobody has anything where it is not given.
*)

val after : float -> t -> t
(** That many of the original's ticks later. *)

(** {1 Who is in it} *)

type move = {
  name : string;  (** the animation's sequence *)
  since : float;  (** ticks since it began *)
  lasts : float;  (** [infinity] for one that stays at its end *)
  again : bool;  (** it goes round and round instead *)
}

type person = {
  number : int;
  one : Mission.one;
  health : float;  (** what is left of it, from 0 to 1 *)
  alive : bool;
  move : move option;  (** instead of standing or walking *)
  tool : string option;  (** what he has in hand, as a knapsack names it *)
  load : Mission.role option;  (** what he carries *)
  aims_at : int option;  (** whom a soldier holds at gunpoint *)
  aboard : bool;  (** he sits in a vehicle *)
  covered : bool;  (** and is not seen in it *)
  indoors : bool;  (** he is in a house, where nobody sees him *)
  things : string list;
      (** what he has at hand, as a knapsack names it; in a house or a vehicle,
          [IT_CARA], his photograph, which brings him out of it *)
  counts : (string * int) list;  (** how many of each, of what can run out *)
  gun : float option;  (** the way its gun points, if it has one *)
  worked : int;
      (** for how many ticks a gate, a barrier, a ladder or a tap has opened,
          less those it has shut for; 1, for a switch that is on *)
}

val people : t -> person list
(** All but who is carried, and what has blown up. *)

val ground : t -> Ground.t

type outcome =
  | Won  (** every objective has blown up, and all the commandos live *)
  | Lost  (** one of them is dead *)

val outcome : t -> outcome option

val why : t -> string
(** The key of the words for it, or [""]. *)

val merit : t -> int
(** How well it went, from 0 to 3. *)

val ruins : t -> Formats.Volumes.swap list
(** What has changed on the map since the mission began. *)

val sunk : t -> (string list * int) option
(** The volumes of a ship that sinks, and how deep it is, in pixels. *)

(** {1 What the player has them do}

    For a commando who is dead, and for a number that is none's, nothing. *)

val go :
  t ->
  int list ->
  run:bool ->
  ?water:Formats.Place.t ->
  Formats.Place.t list ->
  t
(** As {!Order.go_together}, and the green beret over walls where there is no
    other way. Those in a boat that lies still get out, where there is a way on
    from its side; else the one who drives takes it to [water], or towards the
    first of the places. Those in a house come out first. *)

val embark : t -> int -> vehicle:int -> run:bool -> t
(** He goes to it and gets in, if there is room. *)

val can_work : t -> int -> on:int -> bool
(** Whether number [on] is a switch, a gate or a ladder for him. *)

val work : t -> int -> on:int -> run:bool -> t
(** He goes to it, and throws, opens or climbs it. *)

val can_climb : t -> int -> bool
(** Whether he is one who climbs walls, on foot and with his hands free. *)

val on_wall : t -> int -> bool
(** Whether he is on a wall or a ladder. *)

val climb : t -> int -> Ground.wall list -> run:bool -> t
(** He goes to the first of them that he can get to, and over it: up from its
    foot, or down from its top. *)

val has_gun : t -> int -> [ `Stands | `Goes ] option
(** Whether what he is in has a gun, and whether it can go anywhere. *)

val fire : t -> int -> at:Formats.Place.t -> t
(** It shoots there. *)

val enter : t -> int -> house:int -> run:bool -> t
(** He goes to the house's door, waits until it is open and hides there, if it
    is one to hide in and he carries nothing. A soldier who saw him, and who
    leaves his round, goes in after him. *)

val lie_down : t -> int -> t
val stand_up : t -> int -> t

val take : t -> int -> string option -> t
(** Takes a thing in hand, as [IT_PISTOLA], or none. What he carries he puts
    down. Some are used at once: a decoy is put beside him and its switch
    turned, he buries himself in snow, or dives. From there [None] brings him
    out, and nothing else does. *)

val submitting : t -> bool -> t
(** Whether they stand still when a soldier tells them to halt. *)

val sees : t -> int -> Formats.Place.t -> bool
(** Whether that guard would see somebody who stood there now. *)

type target = [ `Yes | `No  (** too far, or behind something *) ]

val aims : t -> int -> at:int -> target option
(** Whether the gun in his hand would hit; [None] where he holds none. *)

val offers : t -> int -> from:int -> bool
(** Whether there is something in it that he could go and take. *)

val collect : t -> int -> from:int -> run:bool -> t
(** He goes and takes what is in a box, or a uniform, if it is for him. *)

val throws : t -> int -> at:Formats.Place.t -> target option
(** Whether the grenade in his hand gets there; [None] where he holds none. *)

val throw : t -> int -> at:Formats.Place.t -> t

val use : t -> int -> on:int -> run:bool -> t
(** What he has in hand, on someone or something: he shoots it, or goes there to
    stab it, lift it or heal him. *)

(** {1 What happened} *)

type cue = {
  sound : string;  (** as [PISTOLA.WAV] is named *)
  at : Formats.Place.t;
}

val cues : t -> cue list
(** What the player hears of the time the last {!after} took, and of what he
    ordered before it. *)

val said : t -> (int * Voice.line) list
(** What the player's men say in that time, in turn. *)

type print = {
  foot : Formats.Place.t;
  way : float;  (** whoever left it went, in degrees *)
  age : float;  (** from 0, fresh, to 1, gone *)
}

val prints : t -> print list
(** In the snow, of feet and of wheels. *)

val craters : t -> Formats.Place.t list

type blast = { at : Formats.Place.t; since : float }

val flames : t -> blast list

val clock : t -> int
(** Whole ticks since it began. *)

val torpedoes : t -> State.torpedo list
(** Those still burning. *)

val blasts : t -> blast list
(** Those still to be seen. *)

val siren : t -> float option
(** How loud it is, up to 1, while it sounds. *)

val sparks : t -> string list
(** The parts of the map along which sparks run now. *)

(** {1 A kept game} *)

val write : t -> from:t -> Form.value
(** As {!Keep.write}. *)

val read : Form.value -> from:t -> t option
