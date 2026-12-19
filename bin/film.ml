module Avi = Formats.Avi
module Cinepak = Formats.Cinepak

let ( let* ) = Result.bind

type t = {
  avi : Avi.t;
  picture : Cinepak.t;  (** as it was last drawn *)
  drawn : int;  (** how many pictures have gone into it *)
  gone : float;
}

let load files name =
  let* bytes = Files.read files ("VIDEO/" ^ name) in
  let* avi =
    Result.map_error
      (fun error -> name ^ ": " ^ Avi.error_to_string error)
      (Avi.of_string bytes)
  in
  let picture = Cinepak.make ~width:avi.width ~height:avi.height in
  Ok { avi; picture; drawn = 0; gone = 0. }

let sound t = t.avi.sound

(* Each picture is made of the one before: none is passed over, and a damaged
   one leaves that as it is. *)
let after seconds t =
  let gone = t.gone +. seconds in
  let wanted =
    Int.min (Array.length t.avi.pictures) (1 + Float.to_int (gone /. t.avi.each))
  in
  for n = t.drawn to wanted - 1 do
    match Cinepak.next t.picture t.avi.pictures.(n) with
    | Ok () | Error `Damaged -> ()
  done;
  { t with gone; drawn = Int.max t.drawn wanted }

let over t = t.gone >= t.avi.each *. float_of_int (Array.length t.avi.pictures)

(* The lessons have half of their rows: all the films look four by three. *)
let draw t canvas =
  Picture.Canvas.paste_whole canvas ~from:(Cinepak.pixels t.picture)
    ~width:t.avi.width ~height:t.avi.height ~wide:(4. /. 3.)
