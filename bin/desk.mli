(** The pictures of the panel over the map, and the panel they make. *)

type t

type man = {
  name : string;
  health : float;  (** what is left of it, from 0 to 1 *)
  led : bool;
  things : string list;  (** what he has at hand *)
}

val load :
  wad:(string -> (Formats.Wad.t, string) result) ->
  Play.Mission.t ->
  (t, string) result
(** Those the mission's men need. [wad] reads one of the game's files. A thing
    the player's men carry whose picture is not known is left out, and said. *)

val panel :
  t ->
  Play.Mission.t ->
  men:man list ->
  tool:string option ->
  width:int ->
  height:int ->
  Picture.Panel.t
(** Its faces are the mission's knapsacks' men, in their order; its items,
    {!items}, with the [tool] in hand as chosen. *)

val items : t -> Play.Mission.t -> men:man list -> string list
(** What all of those who are led have at hand and has a picture, in the order
    the panel shows it. *)

val pointer : t -> string -> Formats.Sprite.t option
(** The picture of that name for the mouse, as [C_FACA.RLE]. *)
