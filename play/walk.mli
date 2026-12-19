(** Someone's way through a mission: standing, or walking a route from stop to
    stop. Time is in the original's ticks, and a speed is how far one goes in a
    tick. *)

(** What one does at a stop that only the world can do for him. *)
type errand =
  | Send of string  (** an event, which others may wait for *)
  | Board of string
      (** into the vehicle of that name, or out of it if he is in it *)
  | Go_in of string  (** into that house *)

type stop = {
  at : Formats.Place.t;
  wait : float;  (** how long one stays there *)
  angle : float option;  (** the way one faces there *)
  speed : float option;  (** on the way there, if not the route's *)
  does : errand list;
}

val stop : Formats.Place.t -> stop
(** One only to go through. *)

type ending =
  | Round  (** from the last stop to the first again *)
  | Back  (** back through the stops, and so on *)
  | Stay
  | Again  (** from the first stop once more, without going there *)
  | Leave  (** off the map *)

type t

val standing : Formats.Place.t -> angle:float -> t

val along :
  ?lead:Formats.Place.t list ->
  stop list ->
  ending ->
  speed:float ->
  from:Formats.Place.t ->
  angle:float ->
  t
(** Walks from [from], by [lead], to the first stop, then on. Stands where there
    is nowhere to go, or no speed to go at. *)

val after : float -> t -> t
(** [after ticks t] is [t] that much later. It stands where it {!asks}. *)

val at_speed : float -> t -> t
(** The same way at another speed, above 0. *)

val at : t -> Formats.Place.t

val angle : t -> float
(** In degrees, from the right and clockwise on the map. *)

val walked : t -> float
(** How far, since it began: what moves the legs. *)

val moving : t -> bool

val on_its_way : t -> bool
(** Not at the route's end, though it may wait at a stop. *)

val asks : t -> errand list
(** What is to be done for him before he goes on. *)

val answered : t -> t
(** It has been. *)

val left : t -> bool
(** His route has led him off the map. *)

val detour : Formats.Place.t list -> t -> t
(** By those places first, at once; nothing, for one who goes nowhere. *)

(** {1 For what does not go straight, as a car}

    It finds its own way to each stop. *)

val heading : t -> (Formats.Place.t * float) option
(** The next stop, and how fast to go there; [None], while it waits. *)

val arrived : t -> t
(** At that stop, or near enough. *)

val moved_to : Formats.Place.t -> angle:float -> t -> t
(** On the way there. *)

(** {1 In a kept game} *)

val stop_form : stop Form.t
val ending_form : ending Form.t
val form : t Form.t
