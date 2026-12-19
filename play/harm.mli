(** What hurts and kills, and what is left of it: bullets, blades, blasts and
    wheels. *)

type harm =
  | Bullet
  | Blade
  | Poison
  | Harpoon
  | Trapped
  | Blast of Mission.blast
  | Crushed
  | Burnt
  | Electric
  | Bite

val shelter : State.t -> State.body -> int option
(** The covered vehicle that takes the hits meant for him, if he is in one. *)

val hit : ?indoors:bool -> State.t -> int -> damage:int -> harm -> State.t
(** [hit t n ~damage harm] is what [harm] does to number [n], or to what
    shelters him. [indoors] reaches one who is in a house. *)

val width : State.body -> from:Formats.Place.t -> float
(** Half its width, as it looks from there. *)

val within : State.t -> int -> (int * State.body) list
(** Who is in the house. *)

val blast :
  State.t ->
  int ->
  Formats.Place.t ->
  by:Mission.blast ->
  radius:float ->
  damage:int ->
  State.t
(** One there, which number [n] makes, and which spares him alone. *)

val explode : State.t -> int -> State.body -> State.t
(** Number [n] blows up, with all it does around it. *)

val is_living : State.body -> bool
(** A man or a dog. *)

val is_vehicle : State.body -> bool

val hit_there : State.t -> Device.part -> damage:int -> harm -> State.t
(** Every man and vehicle on that part of the ground. *)

val open_part : State.t -> Device.part -> open_:bool -> State.t

val spoil : State.t -> Device.part -> State.t
(** Nobody can walk on it any more, and whoever is on it dies. *)

val occupied : State.t -> Device.part -> bool

val refuse : State.t -> int -> State.t
(** He says that he cannot. *)

val answer : State.t -> int -> run:bool -> Voice.line -> State.t
(** He says the line, unless it was said on the first of two clicks. *)
