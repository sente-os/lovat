(** The computer that has the say in a game together: who plays, who leads whom,
    and the beat that all worlds go by. It knows nothing of how what it tells
    gets there. *)

type t
type to_ = All | One of int  (** every player, or one by his number *)

type told = (to_ * Message.from_host) list
(** In the order it is to be sent in. *)

val most : int
(** How many can play: six, as in the original. *)

val itself : int
(** The host's own number as a player. *)

val make : name:string -> t * told

val came : t -> t * int
(** Somebody is at the door; he is a player once he has said hello. *)

val heard : t -> int -> Message.from_guest -> t * told

val left : t -> int -> t * told
(** Nobody leads his men then: any player can take them. *)

val choose : t -> int option -> t * told
(** That mission for everybody, or back to where none is chosen. *)

type unready =
  | Nothing_chosen
  | Alone  (** there is one player *)
  | Loading
  | Not_all_led
  | Idle  (** a player leads nobody *)

val ready : t -> men:int list -> (unit, unready) result
(** Whether it can begin, with those men to be led. *)

val begin_ : t -> halts:bool -> state:Play.Form.value option -> t * told
(** The chosen mission, from its beginning or from there; in the middle of one,
    again. *)

val after :
  t -> float -> men:int list -> state:(unit -> Play.Form.value) -> t * told
(** That many ticks later. [men] are those who can be led, as they are alive;
    [state] is how the host's own world stands, with all the ticks gone by that
    were told before. A player all have waited for too long is out: he is told
    that he is refused. *)
