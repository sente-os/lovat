let ( let* ) = Result.bind

type error = Damaged of Input.error | Unknown_kind

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Unknown_kind -> "it is not a picture of 256 colours"

let checked result = Result.map_error (fun error -> Damaged error) result
let header = 128
let colours_length = 768

(* Pure green, behind the names. *)
let see_through = Colour.on_screen { red = 0; green = 255; blue = 0 }

let palette s =
  let* bytes =
    checked
      (Input.piece s
         ~at:(String.length s - colours_length)
         ~length:colours_length)
  in
  let part n = Char.code (String.get bytes n) in
  Ok
    (Array.init 256 (fun n ->
         Colour.on_screen
           {
             red = part (3 * n);
             green = part ((3 * n) + 1);
             blue = part ((3 * n) + 2);
           }))

(* A byte of 192 and more says how often the next one comes. What the file has
   too little for stays the first colour. *)
let pixels s ~width ~height ~row =
  let colours = Bytes.make (width * height) '\000' in
  let last = String.length s - colours_length in
  let total = row * height in
  let put at colour =
    let x = at mod row and y = at / row in
    if x < width then Bytes.set colours ((y * width) + x) colour
  in
  let rec run from at =
    if at < total && from < last then
      let byte = Char.code (String.get s from) in
      if byte >= 192 && from + 1 < last then (
        let times = Int.min (byte - 192) (total - at) in
        for n = 0 to times - 1 do
          put (at + n) (String.get s (from + 1))
        done;
        run (from + 2) (at + times))
      else (
        put at (String.get s from);
        run (from + 1) (at + 1))
  in
  run header 0;
  colours

let of_string s =
  let* kind = checked (Input.piece s ~at:0 ~length:4) in
  let* left = checked (Input.u16 s 4) in
  let* top = checked (Input.u16 s 6) in
  let* right = checked (Input.u16 s 8) in
  let* bottom = checked (Input.u16 s 10) in
  let* planes = checked (Input.piece s ~at:65 ~length:1) in
  let* row = checked (Input.u16 s 66) in
  let width = right - left + 1 and height = bottom - top + 1 in
  if
    (not (String.equal kind "\x0a\x05\x01\x08" && String.equal planes "\x01"))
    || width <= 0 || height <= 0 || row < width || width > 4096 || height > 4096
  then Error Unknown_kind
  else
    let* palette = palette s in
    let colours = pixels s ~width ~height ~row in
    let cover =
      Bytes.map
        (fun colour ->
          if palette.(Char.code colour) = see_through then '\000' else '\255')
        colours
    in
    Result.map_error
      (fun `Sizes_differ -> Unknown_kind)
      (Sprite.make ~width ~height ~palette ~colours ~cover)
