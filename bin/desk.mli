(** The pictures of the panel over the map, and the panel they make. *)

type t

val load :
  wad:(string -> (Formats.Wad.t, string) result) ->
  Play.Mission.t ->
  (t, string) result
(** Those the mission's men need. [wad] reads one of the game's files. A thing
    the player's men carry whose picture is not known is left out, and said. *)

val panel :
  t ->
  Play.Mission.t ->
  led:string list ->
  width:int ->
  height:int ->
  Picture.Panel.t
(** Its faces are the mission's knapsacks' men, in their order; its items, what
    all of those [led], by name, have at hand. *)
