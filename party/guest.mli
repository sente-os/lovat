(** One who plays in a game together, the host himself among them: what he has
    been told, and the world as he has it. *)

type t

val make : patience:int -> t
(** [patience] is how many ticks may wait for him before he hurries: none for
    the host's own, who is always where the host is. *)

val hello : name:string -> Message.from_guest
val told : t -> Message.from_host -> t

type stage =
  | Outside  (** not let in yet *)
  | Refused of Message.refusal
  | Gathering
  | Choosing of int  (** who leads whom in that mission *)
  | Playing of int

val stage : t -> stage

val to_load : t -> int option
(** The mission that was chosen and is not {!loaded}. *)

val me : t -> int option
val players : t -> (int * string) list

val leader : t -> int -> string option
(** Who leads that man. *)

val mine : t -> int list
(** The men this player leads. *)

val held : t -> string option
val waits_for : t -> string list

val orphans : t -> int list
(** As {!Message.Orphans}; dead ones may be among them. *)

val loaded : t -> Play.World.t -> t * Message.from_guest
(** The chosen mission, as it begins. *)

type gone_by = {
  world : Play.World.t;  (** to be shown: between two ticks too *)
  cues : Play.World.cue list;
  said : (int * Play.Voice.line) list;
  anew : bool;  (** it began, again perhaps *)
  tells : Message.from_guest list;  (** to the host *)
}

val after : t -> float -> t * gone_by option
(** That many ticks later. [None] while no mission is played. *)

val world : t -> Play.World.t option
(** After the last tick, where a mission is played. *)

val state : t -> Play.Form.value
(** How his world stands after the last tick, for who begins as he did. An empty
    one where he has none. *)
