(** One computer's line to another, over TCP. Nothing here waits: each call does
    what can be done at once, so it can be made in every frame. What goes over
    it is a {!Play.Form.value} to a line. *)

type t

val port : int
(** That the host is found at. *)

(** {1 For the host} *)

type door

val open_door : ?port:int -> unit -> (door, string) result

val come_in : door -> t option
(** The next who knocks. *)

val close_door : door -> unit

val own_address : unit -> string option
(** This computer's on its network, to be told to the others. *)

(** {1 For a guest} *)

val may_be_address : char -> bool
(** Digits and dots: names are not looked up, which could take long. *)

val call : ?port:int -> string -> (t, string) result
(** The host at that address. The line may still fail. *)

(** {1 For both} *)

val send : t -> Play.Form.value -> unit

val receive : t -> longest:int -> Play.Form.value list
(** What has come, and sends on what still waits. A line of more than [longest]
    bytes, or one that can't be read, ends it. *)

val is_open : t -> bool
(** The other has answered. *)

val is_over : t -> bool
val close : t -> unit
