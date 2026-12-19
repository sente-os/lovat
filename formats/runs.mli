(** The runs of pixels that the original's [.RLE] pictures are in. *)

val read : string -> pixels:int -> (Bytes.t * Bytes.t) option
(** The colours and the cover of a picture of that many pixels, as
    {!Sprite.make} takes them; [None] where the runs do not fill it. *)
