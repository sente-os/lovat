module Pictures = Map.Make (String)

type t = { pictures : Sprite.t Pictures.t; palettes : int array Pictures.t }

type error =
  | Damaged of Input.error
  | Unknown_picture of string
  | Bad_picture of string

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Unknown_picture name -> Printf.sprintf "%S is no kind of picture known" name
  | Bad_picture name -> Printf.sprintf "the picture %S is damaged" name

let ( let* ) = Result.bind
let damaged result = Result.map_error (fun error -> Damaged error) result

(* 400 bytes of no known use, a count of palettes, the palettes, a count of
   pictures, the pictures. A palette is 256 colours and its name. *)
let palettes_at = 400
let colours_length = 512
let palette_name_length = 13
let palette_length = colours_length + palette_name_length
let header_length = 64

let palette s at =
  let* bytes = damaged (Input.piece s ~at ~length:colours_length) in
  let* name =
    damaged (Input.name s ~at:(at + colours_length) ~length:palette_name_length)
  in
  Ok (name, Array.init 256 (fun i -> String.get_uint16_le bytes (2 * i)))

(* A plain picture's rows each end with their first two pixels again, and the
   whole with one byte more. *)
let rows data ~width ~height =
  if String.length data < (width + 2) * height then None
  else
    let colours = Bytes.create (width * height) in
    for y = 0 to height - 1 do
      Bytes.blit_string data (y * (width + 2)) colours (y * width) width
    done;
    Some (colours, Bytes.make (width * height) '\002')

(* No picture of the original's is near this wide or high; a damaged size is
   refused before room is made for it. *)
let largest_side = 8192

let picture s ~palettes at =
  let* name = damaged (Input.name s ~at ~length:32) in
  let* length = damaged (Input.u32 s (at + 32)) in
  let* height = damaged (Input.u32 s (at + 48)) in
  let* width = damaged (Input.u32 s (at + 52)) in
  let* data = damaged (Input.piece s ~at:(at + header_length) ~length) in
  let* () =
    if width <= largest_side && height <= largest_side then Ok ()
    else Error (Bad_picture name)
  in
  let after = at + header_length + length in
  let* pixels, palette_at =
    match Filename.extension name with
    | ".RLE" ->
        (* A table of where each row begins comes first: 16 bytes, then 4 a
           row. The runs say the same. *)
        Ok (Runs.read data ~pixels:(width * height), after + 16 + (4 * height))
    | ".BMP" -> Ok (rows data ~width ~height, after)
    | _ -> Error (Unknown_picture name)
  in
  let* number = damaged (Input.u32 s palette_at) in
  match pixels with
  | Some (colours, cover) when number < Array.length palettes ->
      let* sprite =
        Result.map_error
          (fun `Sizes_differ -> Bad_picture name)
          (Sprite.make ~width ~height ~palette:palettes.(number) ~colours ~cover)
      in
      Ok (name, sprite, palette_at + 4)
  | Some _ | None -> Error (Bad_picture name)

let of_string s =
  let* palette_count = damaged (Input.u32 s palettes_at) in
  let first = palettes_at + 4 in
  let rec palettes_from read i =
    if i = palette_count then Ok (Array.of_list (List.rev read))
    else
      let* next = palette s (first + (i * palette_length)) in
      palettes_from (next :: read) (i + 1)
  in
  let* named = palettes_from [] 0 in
  let palettes = Array.map snd named in
  let pictures_at = first + (palette_count * palette_length) in
  let* count = damaged (Input.u32 s pictures_at) in
  let rec pictures read left at =
    if left = 0 then Ok read
    else
      let* name, sprite, next = picture s ~palettes at in
      pictures (Pictures.add name sprite read) (left - 1) next
  in
  let* pictures = pictures Pictures.empty count (pictures_at + 4) in
  Ok { pictures; palettes = Pictures.of_seq (Array.to_seq named) }

let find t name = Pictures.find_opt (String.uppercase_ascii name) t.pictures

let find_as t name ~palette =
  match
    (find t name, Pictures.find_opt (String.uppercase_ascii palette) t.palettes)
  with
  | Some sprite, Some palette -> Some (Sprite.recoloured sprite palette)
  | Some _, None | None, _ -> None

let names t = List.map fst (Pictures.bindings t.pictures)
