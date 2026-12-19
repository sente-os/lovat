(** Which of a figure's pictures shows what one does in a mission. *)

val of_person :
  Formats.Animation.t ->
  World.person ->
  (Formats.Animation.sequence * int) option
(** A sequence and a frame of it. Where the animation has none for what he does,
    he stands; [None], where it has no sequence at all. *)
