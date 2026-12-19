type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type t = { width : int; height : int; pixels : pixels }

let create ~width ~height =
  if width <= 0 || height <= 0 then invalid_arg "Canvas.create: an empty canvas";
  let pixels =
    Bigarray.Array1.create Bigarray.int16_unsigned Bigarray.c_layout
      (width * height)
  in
  Bigarray.Array1.fill pixels 0;
  { width; height; pixels }

let width t = t.width
let height t = t.height
let pixels t = t.pixels
let holds t ~x ~y = x >= 0 && x < t.width && y >= 0 && y < t.height

let set t ~x ~y colour =
  if holds t ~x ~y then t.pixels.{(y * t.width) + x} <- colour

(* Each colour without the lowest bit of its red, green and blue, so that
   halving moves no bit from one into the next. *)
let without_lowest = 0xf7de

let mix t ~x ~y colour =
  if holds t ~x ~y then
    let at = (y * t.width) + x in
    t.pixels.{at} <-
      ((t.pixels.{at} land without_lowest) lsr 1)
      + ((colour land without_lowest) lsr 1)

let lay t ~x ~y (pixel : Formats.Sprite.pixel) =
  match pixel with
  | Clear -> ()
  | Half colour -> mix t ~x ~y colour
  | Whole colour -> set t ~x ~y colour

let copy_part ~from ~x ~y t =
  if x < 0 || y < 0 || x + t.width > from.width || y + t.height > from.height
  then invalid_arg "Canvas.copy_part: outside the picture";
  for row = 0 to t.height - 1 do
    Bigarray.Array1.(
      blit
        (sub from.pixels (((y + row) * from.width) + x) t.width)
        (sub t.pixels (row * t.width) t.width))
  done

let to_ppm t =
  let b = Buffer.create ((t.width * t.height * 3) + 32) in
  Printf.bprintf b "P6\n%d %d\n255\n" t.width t.height;
  for at = 0 to (t.width * t.height) - 1 do
    let colour = t.pixels.{at} in
    Buffer.add_uint8 b ((colour lsr 11) * 255 / 31);
    Buffer.add_uint8 b ((colour lsr 5) land 63 * 255 / 63);
    Buffer.add_uint8 b (colour land 31 * 255 / 31)
  done;
  Buffer.contents b
