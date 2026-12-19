(** The world as it stands, and the least that can be asked of it or done to it.
    Every other module of the world is built on this one. *)

module People : Map.S with type key = int

type move = { name : string; since : float; lasts : float; again : bool }
type errand = Stab | Lift | Board | Heal | Enter | Collect | Talk | Work

(* What he is about to do with his hands, and what or whom to. *)
type deed =
  | Stabs of int
  | Injects of int
  | Lays of int * Formats.Place.t
  | Picks_up of int
  | Throws of Formats.Place.t

(* A uniform he has to put on is put on once nobody sees him. *)
type uniform = Without | Folded | Wanted | Worn

(* What one hides in: for how many ticks, and whether it has worked yet. *)
type cover = { under : [ `Snow | `Water ]; since : int; hidden : bool }
type cue = { sound : string; at : Formats.Place.t }
type blast = { at : Formats.Place.t; since : float }

type torpedo = {
  at : Formats.Place.t;
  angle : float;
  by : int;  (** the boat it is from *)
  left : float;  (** of its way *)
}

type print = { foot : Formats.Place.t; way : float; age : float }

(* One that a soldier can follow: many others lie between it and the next. *)
type track = {
  whose : int;
  spot : Formats.Place.t;
  points : float;
  left_at : int;
}

(* What soldiers hear. *)
type noise = {
  place : Formats.Place.t;
  radius : float;
  by : int;
  decoy : bool;
  danger : bool;  (** as of a shot, and not of a call *)
  blast : bool;
}

type climb = {
  foot : Formats.Place.t;
  top : Formats.Place.t;
  up : bool;
  gone : float;
}

(* Where one is who has gone into a house, and what he is to do outside: those
   told in the same tick go together. *)
type order_out = { places : Formats.Place.t list; run : bool; told : int }
type stay = { house : int; spent : int; out : order_out option }

(* What the gun of a vehicle is to hit: somebody, or a place. *)
type shot_at = { spot : Formats.Place.t; whom : int option }

(* Bullets still to come of a burst, across where he aims. *)
type burst = {
  aim : Formats.Place.t;
  shots : int;
  left : int;
  arc : float;  (** to each side of it, in degrees *)
  every : int;  (** so many ticks *)
  damage : int;
}

type body = {
  man : Mission.one;
  like : int option;
      (** whom he was made again from, if not there from the beginning *)
  life : int;
  full : int;
  dead : bool;
  gone : bool;  (** blown up *)
  carried : bool;
  packed_by : int option;  (** folded in his knapsack *)
  folds : (int * int) option;  (** ticks until it is, and in whose *)
  mind : Mind.t option;
  round : Walk.t option;  (** where he left it *)
  bound : Formats.Place.t option;  (** where he goes instead *)
  blocked : bool;
  held : string option;
  carries : int option;
  errand : (errand * int * bool) option;  (** what, whom, and running *)
  doing : move option;
  deed : (int * deed) option;  (** ticks until it is done *)
  rest : int;  (** ticks until he can shoot again *)
  rounds : (string * int) list;  (** for those weapons that can run out *)
  owns : string list;  (** all his knapsack has room for *)
  ticks : int option;  (** left until a bomb goes off *)
  laid : int option;  (** when a bomb was, by the clock *)
  set : bool;  (** a trap that is, or a box with something in it *)
  uniform : uniform;
  plain : string;  (** the name of his pictures in his own clothes *)
  listens : (int * int) option;
      (** to whom he talks with, and for how many ticks more *)
  burst : burst option;
  wanted : bool;
  hurt : bool;  (** hit since he last thought *)
  fuse : bool;  (** explodes in the next tick *)
  burns : int option;  (** for how many ticks its explosion has gone on *)
  rides : (int * int) option;  (** a vehicle, and a seat of it from 0 *)
  legs : Ground.stage list;  (** what is left of a way over walls *)
  climbs : climb option;
  hurries : bool;  (** a vehicle that goes at its faster speed *)
  stuck : int;  (** for how many ticks a vehicle has not got on *)
  before : Formats.Place.t;  (** where he was a tick ago *)
  things : string list;  (** at hand in his knapsack *)
  uses : int;  (** left of his first-aid kit *)
  cover : cover option;
  sounds : bool;  (** a decoy that is turned on *)
  indoors : stay option;
  follows : int option;  (** the house he saw someone go into *)
  door : int;  (** a house's: how far it is open, of {!door_open} *)
  unused : int;  (** for how many ticks nobody has gone through it *)
  trod : Formats.Place.t;  (** where he left his last print *)
  noticed : (int * int) list;
      (** by whose they were, when the last track he saw was left *)
  drives : Walk.t option;
      (** the route he takes a vehicle on, or that it takes by itself *)
  way : string;  (** the name of the route he is on *)
  calls : (int * Route.t option) option;
      (** ticks until he comes out of the house where he waits, and his route *)
  reserve : int;  (** the soldiers left in a barracks *)
  captive : bool;
  pace : float;  (** how fast a train goes *)
  gun : float;  (** the way a vehicle's gun points *)
  aims : shot_at option;
  on : bool;  (** a switch that is, or what is open *)
  wants : bool;  (** to be so: a gate takes its time *)
  moves : int;  (** how far it is open, in ticks, or how long it has gone *)
  rings : int;  (** a telephone's, left *)
  busy_for : int;  (** ticks for which he does what his job is *)
  temper : int;  (** a dog's, or how far one is with his job *)
}

type outcome = Won | Lost

(* What the mission's rules and those in it wait for. *)
type news =
  | Event of { name : string; to_ : int option  (** if not for all *) }
  | Blown of string  (** it has begun to go *)
  | Gone of string  (** and there is nothing left of it *)
  | Boarded of string  (** by one of the player's men *)

(* Why, by the key of the words for it. *)
type verdict = { outcome : outcome; why : string }

type trip = {
  line : Mission.trip;
  ends : (Formats.Place.t * Formats.Place.t) option;
  armed : bool;
}

type t = {
  mission : Mission.t;
  submits : bool;  (** the player's men stand still when told to halt *)
  objectives : string list;
  verdict : verdict option;
  coming : (int * verdict) option;  (** ticks until that is the verdict *)
  leaving : int option;  (** ticks for which the men are driven off *)
  fired : string list;  (** the mission's own rules that happen only once *)
  news : news list;  (** of this tick, last first *)
  later : (int * string) list;  (** ticks until each event *)
  trips : trip list;
  siren : int option;  (** for how long it has sounded, if it has begun *)
  sinks : (string list * int) option;
      (** the parts of a ship that does, and the clock when it began *)
  honks : int list;  (** the vehicles that sound their horns *)
  harmed : int;  (** what the player's men have suffered *)
  belt : float;  (** how fast a mine's belt runs, and its aim *)
  belt_aim : float;
  ground : Ground.t;
  bodies : body People.t;
  part : float;  (** of a tick, gone since the last whole one *)
  clock : int;
  noises : noise list;
  cues : cue list;  (** since the last {!after} *)
  heard : cue list;  (** up to its end *)
  says : (int * Voice.line) list;  (** since the last {!after}, last first *)
  said : (int * Voice.line) list;  (** up to its end, in turn *)
  blasts : blast list;
  flames : blast list;
  torpedoes : torpedo list;  (** on their way *)
  craters : Formats.Place.t list;
  prints : print list;  (** the newest first, as [tracks] *)
  tracks : track list;
}

type person = {
  number : int;
  one : Mission.one;
  health : float;
  alive : bool;
  move : move option;
  tool : string option;
  load : Mission.role option;
  aims_at : int option;
  aboard : bool;
  covered : bool;
  indoors : bool;
  things : string list;
  counts : (string * int) list;
  gun : float option;  (** the way its gun points, if it has one *)
  worked : int;
      (** for how many ticks a gate, a barrier, a ladder or a tap has opened,
          less those it has shut for; 1, for a switch that is on *)
}

type target = [ `Yes | `No ]

val touching : float
(** How near the middles of two men who touch are. *)

val on_water : Mission.vehicle -> bool

val has_skill : Mission.vehicle -> body -> bool
(** Whether they have the skill that vehicle needs to be driven. *)

val wide : float
(** Half a man's width. *)

val off_side :
  Mission.vehicle ->
  at:Formats.Place.t ->
  angle:float ->
  Formats.Place.t ->
  float
(** How far it is from a vehicle's side; 0 and less on it. *)

val at_side :
  Mission.vehicle ->
  at:Formats.Place.t ->
  angle:float ->
  towards:float ->
  Formats.Place.t
(** Where one touches it, that way from its middle. *)

val girth : Mission.vehicle -> float
(** How far its furthest side is from its middle. *)

val is_soldier : body -> bool
val is_barrel : body -> bool
val is_decoy : body -> bool
val is_ours : body -> bool
val place : body -> Formats.Place.t

val acts : body -> bool
(** Neither dead nor gone. *)

val there : body -> bool
(** In the world, and nobody carries it. *)

val outside : body -> bool
(** There, and not in a house. *)

val lying : body -> bool

val stoops : body -> bool
(** Half as tall as he is, at his rifle's sights. *)

val disguised : body -> bool
(** In a uniform, and doing nothing that gives him away. *)

val body_of : ?things:string list -> ?owns:string list -> Mission.one -> body

val decoy : Formats.Place.t -> Mission.one
(** One that the player has put down there. *)

val has_current : t -> bool
(** Whether the mission's fences give a shock. *)

val has_sparks : t -> bool
(** Whether sparks run along them, or what else has them. *)

val make :
  Ground.t ->
  objectives:string list ->
  ?knapsacks:(string * Mission.item list) list ->
  ?mission:Mission.t ->
  Mission.one list ->
  t

val ground : t -> Ground.t
val find : t -> int -> body option
val change : t -> int -> (body -> body) -> t
val cue : t -> string -> Formats.Place.t -> t
val say : t -> int -> Voice.line -> t

val noise :
  ?danger:bool -> ?blast:bool -> t -> by:int -> Formats.Place.t -> float -> t
(** It can be heard that far, and is one of danger unless told. *)

val send : ?to_:int -> t -> string -> t
(** An event, for one alone or for all. *)

val tell : t -> news -> t
val by_name : t -> string -> (int * body) option

val is_gun : body -> bool
(** One that stands. *)

val standing : body -> angle:float -> body
(** He stops, facing that way. *)

val still : body -> body
(** He stops as he is. *)

val distance : Formats.Place.t -> Formats.Place.t -> float

val facing : Formats.Place.t -> Formats.Place.t -> float
(** The way from the one to the other. *)

val towards : Formats.Place.t -> angle:float -> far:float -> Formats.Place.t
(** The place that far that way. *)

val play : string -> float -> body -> body
(** He does that sequence for so many ticks. *)

val beside : t -> body -> Formats.Place.t option
(** A free place next to him. *)

val drop : t -> int -> t
(** He puts down what he carries. *)

val ours : t -> int -> body option
(** One of the player's men who can be led. *)

val busy : body -> bool
(** Doing something that cannot be broken off. *)
