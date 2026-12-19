(** Which part of the map is seen, and how large: it fills a room on the screen,
    or as much of it as there is map for. *)

type t

val make : map:int * int -> room:int * int -> t
(** The map's top left corner, at its own size.
    @raise Invalid_argument where a side of either is not above zero. *)

val in_room : t -> int * int -> t
(** In a room of another size: what was in the middle stays there.
    @raise Invalid_argument as {!make}. *)

val scale : t -> float
(** How many of the screen's pixels one of the map's is across. *)

val scaled : t -> float -> t
(** At that scale, or the nearest there is: the map is never smaller than its
    room, unless it is so at its own size, nor larger than 3.4 times that. What
    was in the middle stays there. *)

val look_at : t -> int * int -> t
(** That place on the map in the middle, or as near to it as the map's edges let
    it be. *)

val move : t -> across:float -> down:float -> t
(** By so many of the screen's pixels, up to the map's edges. *)

val along : t -> float -> t
(** From the map's top left corner, for 0., to its bottom right, for 1. *)

val middle : t -> int * int
(** The place on the map that is there. *)

val shown : t -> int * int
(** How much of the room the map fills, its width and its height. *)

val seen : t -> int * int * int * int
(** The part of the map that is needed to fill it: its left, its top, its width
    and its height, all within the map. *)

val on_map : t -> int * int -> int * int
(** What place on the map is that far into what is {!shown}. *)

val on_screen : t -> int * int -> int * int
(** The other way. *)

val draw : t -> Canvas.t -> onto:Canvas.t -> x:int -> y:int -> unit
(** [draw t part ~onto ~x ~y] puts on [onto] what is shown, its top left corner
    at [x], [y], from [part], the part of the map that {!seen} tells. *)
