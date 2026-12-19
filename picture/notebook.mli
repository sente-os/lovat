(** The map notebook at the screen's side, which slides out and back. Time is in
    the original's ticks. *)

type t

val away : width:int -> height:int -> t
(** Put away, so that only its edge shows. A wide one shows less of itself. *)

val pull : t -> t
(** It slides out from here on. *)

val after : float -> over:bool -> t -> t
(** That much later, with the mouse over it or not: it slides back, and is put
    away, once the mouse is gone. *)

val is_out : t -> bool
(** Pulled, and not yet let go. *)

val shown : t -> float
(** How much of its width shows, up to 1. *)
