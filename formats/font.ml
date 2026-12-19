type letter = {
  width : int;
  height : int;
  left : int;
  down : int;
  advance : int;
  solid : int -> int -> int option;
}

type t = letter option array
type error = Damaged of Input.error | Bad_letter of char

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Bad_letter letter -> Printf.sprintf "the letter %C is damaged" letter

let ( let* ) = Result.bind
let damaged result = Result.map_error (fun error -> Damaged error) result
let signed n = if n >= 0x8000_0000 then n - 0x1_0000_0000 else n

(* Two bytes, then the letters: six numbers of four bytes, then a byte a
   pixel, 128 for nothing. *)
let first_at = 2
let header_length = 24
let largest_side = 256

let letter s at =
  let number n = damaged (Input.u32 s (at + (4 * n))) in
  let* width = number 0 in
  let* height = number 1 in
  let* before = number 2 in
  let* after = number 3 in
  let* down = number 4 in
  let* code = number 5 in
  let code = code land 255 in
  let* () =
    if width <= largest_side && height <= largest_side then Ok ()
    else Error (Bad_letter (Char.chr code))
  in
  let length = width * height in
  let* pixels = damaged (Input.piece s ~at:(at + header_length) ~length) in
  let before = signed before and after = signed after in
  let solid x y =
    if x < 0 || y < 0 || x >= width || y >= height then None
    else
      match Char.code pixels.[(y * width) + x] with
      | 128 -> None
      | solid -> Some (Int.min 15 solid)
  in
  let solid = if code = Char.code ' ' then fun _ _ -> None else solid in
  Ok
    ( code,
      {
        width;
        height;
        left = -before;
        down = signed down;
        advance = width - after - before;
        solid;
      },
      at + header_length + length )

let of_string s =
  let letters = Array.make 256 None in
  (* A few bytes are left after the last. *)
  let rec read at =
    if String.length s - at < header_length then Ok letters
    else
      let* code, letter, next = letter s at in
      letters.(code) <- Some letter;
      read next
  in
  let* (_ : string) = damaged (Input.piece s ~at:0 ~length:first_at) in
  read first_at

let letter t code = t.(Char.code code)
