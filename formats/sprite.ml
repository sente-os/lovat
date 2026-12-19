type pixel = Clear | Half of int | Whole of int

type t = {
  width : int;
  height : int;
  palette : int array;
  colours : Bytes.t;
  cover : Bytes.t;
}

let width t = t.width
let height t = t.height

let make ~width ~height ~palette ~colours ~cover =
  let pixels = width * height in
  if
    width > 0 && height > 0
    && Array.length palette = 256
    && Bytes.length colours = pixels
    && Bytes.length cover = pixels
  then Ok { width; height; palette; colours; cover }
  else Error `Sizes_differ

let recoloured t palette =
  if Array.length palette <> 256 then
    invalid_arg "Sprite.recoloured: not 256 colours";
  { t with palette }

let pixel t ~x ~y =
  if x < 0 || x >= t.width || y < 0 || y >= t.height then
    invalid_arg "Sprite.pixel: outside the picture";
  let at = (y * t.width) + x in
  let colour = t.palette.(Char.code (Bytes.get t.colours at)) in
  match Bytes.get t.cover at with
  | '\000' -> Clear
  | '\001' -> Half colour
  | _ -> Whole colour
