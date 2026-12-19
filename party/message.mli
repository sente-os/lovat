(** What the computers of a game together tell each other. One of them, the
    host's, has the say; the others are its guests, and the host is a guest of
    its own. *)

val version : int
(** Of all that is in this module, and of the rules of the game: two that are
    not the same can't play together. *)

type refusal = Other_version | Started | Full | Name_in_use | Too_slow

type from_guest =
  | Hello of { version : int; name : string }
  | Ready  (** the mission is loaded *)
  | Lead of { man : int; on : bool }  (** or leave him *)
  | Order of Play.Command.t
  | Hold  (** the game, or let it go on *)
  | Reached of int  (** that tick *)
  | Drifted  (** he is not where the host is *)

type from_host =
  | Welcome of { you : int }
  | Refused of refusal
  | Players of (int * string) list  (** by their numbers, the host first *)
  | Mission of int option  (** to be loaded, or none yet *)
  | Leaders of (int * int) list  (** a man, and which player leads him *)
  | Begin of { halts : bool; state : Play.Form.value option }
      (** [halts] as {!Play.World.submitting}; from the mission's beginning, or
          from there on *)
  | Tick of Play.Command.t list  (** a tick goes by after these orders *)
  | Check of string  (** the {!digest} of the world now *)
  | State of Play.Form.value  (** it is this now *)
  | Held of string option  (** by whom *)
  | Waits_for of string list  (** those who are far behind *)
  | Orphans of int list
      (** men whose player has left, whom somebody has to take before the game
          goes on *)

val digest : Play.Form.value -> string
(** The same for two worlds that differ in their numbers' last digits alone. *)

val from_guest : from_guest Play.Form.t
val from_host : from_host Play.Form.t
