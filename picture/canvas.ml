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
let clear t = Bigarray.Array1.fill t.pixels 0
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

let mix_within t corners colour =
  match corners with
  | [] -> ()
  | ((_, first_y) as first) :: _ ->
      let top, bottom =
        List.fold_left
          (fun (top, bottom) (_, y) -> (Float.min top y, Float.max bottom y))
          (first_y, first_y) corners
      in
      (* The first whose middle is not before [at]. *)
      let first_from at = Float.to_int (Float.ceil (at -. 0.5)) in
      let rec sides = function
        | a :: (b :: _ as rest) -> (a, b) :: sides rest
        | [ last ] -> [ (last, first) ]
        | [] -> []
      in
      let sides = sides corners in
      for
        y = Int.max 0 (first_from top)
        to Int.min t.height (first_from bottom) - 1
      do
        let middle = float_of_int y +. 0.5 in
        let left, right =
          List.fold_left
            (fun (left, right) ((x0, y0), (x1, y1)) ->
              if Bool.equal (y0 <= middle) (y1 <= middle) then (left, right)
              else
                let x = x0 +. ((middle -. y0) /. (y1 -. y0) *. (x1 -. x0)) in
                (Float.min left x, Float.max right x))
            (Float.infinity, Float.neg_infinity)
            sides
        in
        if left < right then
          for
            x = Int.max 0 (first_from left)
            to Int.min t.width (first_from right) - 1
          do
            mix t ~x ~y colour
          done
      done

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

let paste t ~from ~x ~y =
  let first = Int.max 0 (-x) in
  let length = Int.min from.width (t.width - x) - first in
  if length > 0 then
    for row = Int.max 0 (-y) to Int.min from.height (t.height - y) - 1 do
      Bigarray.Array1.(
        blit
          (sub from.pixels ((row * from.width) + first) length)
          (sub t.pixels (((y + row) * t.width) + x + first) length))
    done

let paste_picked t ~from ~x ~y ~columns ~rows =
  let nearest length n = Int.max 0 (Int.min (length - 1) n) in
  let columns = Array.map (nearest from.width) columns in
  let rows = Array.map (nearest from.height) rows in
  let first = Int.max 0 (-x) in
  let last = Int.min (Array.length columns) (t.width - x) - 1 in
  for row = Int.max 0 (-y) to Int.min (Array.length rows) (t.height - y) - 1 do
    let source = rows.(row) * from.width in
    let target = ((y + row) * t.width) + x in
    for column = first to last do
      t.pixels.{target + column} <- from.pixels.{source + columns.(column)}
    done
  done

let box t ~left ~top ~right ~bottom colour =
  for x = left to right do
    set t ~x ~y:top colour;
    set t ~x ~y:bottom colour
  done;
  for y = top to bottom do
    set t ~x:left ~y colour;
    set t ~x:right ~y colour
  done

let lay_sprite t ?(mirrored = false) ?(from = 0) ~x ~y sprite =
  let width = Formats.Sprite.width sprite in
  for row = from to Formats.Sprite.height sprite - 1 do
    for column = 0 to width - 1 do
      let its = if mirrored then width - 1 - column else column in
      lay t ~x:(x + column) ~y:(y + row)
        (Formats.Sprite.pixel sprite ~x:its ~y:row)
    done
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

let paste_whole t ~from ~width ~height ~wide =
  let high = Int.min t.height (Float.to_int (float_of_int t.width /. wide)) in
  let across = Int.min t.width (Float.to_int (float_of_int high *. wide)) in
  let left = (t.width - across) / 2 and top = (t.height - high) / 2 in
  clear t;
  for y = 0 to high - 1 do
    let row = y * height / high * width in
    for x = 0 to across - 1 do
      set t ~x:(left + x) ~y:(top + y)
        (Bigarray.Array1.get from (row + (x * width / across)))
    done
  done

let blend t a b ~part =
  let same other = other.width = t.width && other.height = t.height in
  if not (same a && same b) then invalid_arg "Canvas.blend: sizes differ";
  let part = Float.to_int (Float.max 0. (Float.min 1. part) *. 32.) in
  (* Green above the other two, so that none runs into the next. *)
  let spread n = n lor (n lsl 16) land 0x07e0f81f in
  for n = 0 to (t.width * t.height) - 1 do
    let from = spread (Bigarray.Array1.get a.pixels n) in
    let into = spread (Bigarray.Array1.get b.pixels n) in
    let mixed =
      (((from * (32 - part)) + (into * part)) lsr 5) land 0x07e0f81f
    in
    Bigarray.Array1.set t.pixels n (mixed lor (mixed lsr 16) land 0xffff)
  done
