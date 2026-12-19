type error = Damaged of Input.error | Unknown_kind | Bad_pixels

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Unknown_kind -> "the picture is of no kind known"
  | Bad_pixels -> "the picture's pixels do not fill it"

let ( let* ) = Result.bind
let damaged result = Result.map_error (fun error -> Damaged error) result

(* A row's bytes are made up to a multiple of four, and the last row is
   first. *)
let plain data ~width ~height =
  let stride = (width + 3) / 4 * 4 in
  if String.length data < stride * height then None
  else
    let colours = Bytes.create (width * height) in
    for y = 0 to height - 1 do
      Bytes.blit_string data
        ((height - 1 - y) * stride)
        colours (y * width) width
    done;
    Some colours

(* Windows' own runs: a count and a colour; or 0 and 0, the row's end; 1, the
   picture's; 2, how far to go right and up; any other, that many colours,
   made up to an even number. The last row is first here too. *)
let packed data ~width ~height =
  let colours = Bytes.make (width * height) '\000' in
  let length = String.length data in
  let byte at = Char.code data.[at] in
  let at ~x ~y = ((height - 1 - y) * width) + x in
  let rec run ~from ~x ~y =
    if from + 1 >= length then None
    else
      match (byte from, byte (from + 1)) with
      | 0, 0 -> run ~from:(from + 2) ~x:0 ~y:(y + 1)
      | 0, 1 -> Some colours
      | 0, 2 ->
          if from + 3 >= length then None
          else
            run ~from:(from + 4)
              ~x:(x + byte (from + 2))
              ~y:(y + byte (from + 3))
      | 0, count ->
          if from + 2 + count > length || not (fits ~x ~y count) then None
          else (
            Bytes.blit_string data (from + 2) colours (at ~x ~y) count;
            run ~from:(from + 2 + ((count + 1) / 2 * 2)) ~x:(x + count) ~y)
      | count, _ ->
          if not (fits ~x ~y count) then None
          else (
            Bytes.fill colours (at ~x ~y) count data.[from + 1];
            run ~from:(from + 2) ~x:(x + count) ~y)
  and fits ~x ~y count = y < height && x + count <= width in
  run ~from:0 ~x:0 ~y:0

let palette s ~at ~count =
  let* bytes = damaged (Input.piece s ~at ~length:(4 * count)) in
  let part n which =
    if n < count then Char.code bytes.[(4 * n) + which] else 0
  in
  Ok
    (Array.init 256 (fun n ->
         Colour.on_screen { red = part n 2; green = part n 1; blue = part n 0 }))

(* As in wad.ml: no picture is near this, and a damaged size is refused. *)
let largest_side = 8192

let of_string s =
  let* kind = damaged (Input.piece s ~at:0 ~length:2) in
  let* pixels_at = damaged (Input.u32 s 10) in
  let* header = damaged (Input.u32 s 14) in
  let* width = damaged (Input.u32 s 18) in
  let* height = damaged (Input.u32 s 22) in
  let* depth = damaged (Input.u16 s 28) in
  let* packing = damaged (Input.u32 s 30) in
  let* used = damaged (Input.u32 s 46) in
  let count = if used = 0 then 256 else used in
  let* () =
    if String.equal kind "BM" && depth = 8 && count <= 256 then Ok ()
    else Error Unknown_kind
  in
  let* () =
    if
      width > 0 && height > 0 && width <= largest_side && height <= largest_side
    then Ok ()
    else Error Bad_pixels
  in
  let* palette = palette s ~at:(14 + header) ~count in
  let* data =
    damaged
      (Input.piece s ~at:pixels_at
         ~length:(Int.max 0 (String.length s - pixels_at)))
  in
  let pixels = width * height in
  let whole = Option.map (fun c -> (c, Bytes.make pixels '\002')) in
  let* colours, cover =
    let read =
      match packing with
      | 0 -> Ok (whole (plain data ~width ~height))
      | 1 -> Ok (whole (packed data ~width ~height))
      | 4 -> Ok (Runs.read data ~pixels)
      | _ -> Error Unknown_kind
    in
    Result.bind read (Option.to_result ~none:Bad_pixels)
  in
  Result.map_error
    (fun `Sizes_differ -> Bad_pixels)
    (Sprite.make ~width ~height ~palette ~colours ~cover)
