type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

let entries = 256

(* A book's entry is four pixels, two by two. *)
type books = { large : int array; small : int array }

type t = {
  width : int;
  height : int;
  pixels : pixels;
  mutable strips : books list;  (** each strip of the picture has its own *)
}

exception Damaged

let make ~width ~height =
  if width <= 0 || height <= 0 then invalid_arg "Cinepak.make: no picture";
  let pixels =
    Bigarray.Array1.create Bigarray.int16_unsigned Bigarray.c_layout
      (width * height)
  in
  Bigarray.Array1.fill pixels 0;
  { width; height; pixels; strips = [] }

let pixels t = t.pixels
let width t = t.width
let height t = t.height

let empty () =
  { large = Array.make (4 * entries) 0; small = Array.make (4 * entries) 0 }

let copy { large; small } =
  { large = Array.copy large; small = Array.copy small }

let u8 s at =
  if at < 0 || at >= String.length s then raise_notrace Damaged
  else Char.code (String.get s at)

let u16 s at = (u8 s at lsl 8) lor u8 s (at + 1)
let u24 s at = (u8 s at lsl 16) lor u16 s (at + 1)
let u32 s at = (u16 s at lsl 16) lor u16 s (at + 2)

let s8 s at =
  let n = u8 s at in
  if n > 127 then n - 256 else n

let within n = Int.max 0 (Int.min 255 n)

let colour ~light ~u ~v =
  Colour.on_screen
    {
      red = within (light + (2 * v));
      green = within (light - (u / 2) - v);
      blue = within (light + (2 * u));
    }

(* Which bits of a word are set says which of 32 things follow. *)
type bits = { mutable word : int; mutable left : int }

let bit bits s at =
  if bits.left = 0 then (
    bits.word <- u32 s !at;
    at := !at + 4;
    bits.left <- 32);
  bits.left <- bits.left - 1;
  (bits.word lsr bits.left) land 1 = 1

let read_book book s ~kind ~from ~until =
  let some = kind land 0x100 <> 0 and grey = kind land 0x400 <> 0 in
  let size = if grey then 4 else 6 in
  let at = ref from in
  let bits = { word = 0; left = 0 } in
  let entry = ref 0 in
  while !entry < entries && !at < until do
    if (not some) || bit bits s at then (
      if !at + size > until then raise_notrace Damaged;
      let u, v = if grey then (0, 0) else (s8 s (!at + 4), s8 s (!at + 5)) in
      for n = 0 to 3 do
        book.((4 * !entry) + n) <- colour ~light:(u8 s (!at + n)) ~u ~v
      done;
      at := !at + size);
    incr entry
  done

let set t x y colour =
  if x < t.width && y < t.height then
    Bigarray.Array1.set t.pixels ((y * t.width) + x) colour

(* One entry over the whole block, each of its pixels two by two. *)
let one_small t book n ~x ~y =
  for k = 0 to 3 do
    let colour = book.((4 * n) + k) in
    let left = x + (2 * (k land 1)) and top = y + (2 * (k lsr 1)) in
    set t left top colour;
    set t (left + 1) top colour;
    set t left (top + 1) colour;
    set t (left + 1) (top + 1) colour
  done

let four_large t book s at ~x ~y =
  for part = 0 to 3 do
    let n = u8 s (at + part) in
    let left = x + (2 * (part land 1)) and top = y + (2 * (part lsr 1)) in
    for k = 0 to 3 do
      set t (left + (k land 1)) (top + (k lsr 1)) book.((4 * n) + k)
    done
  done

let read_blocks t { large; small } s ~kind ~from ~until ~top ~bottom =
  let some = kind land 0x100 <> 0 and only_small = kind land 0x200 <> 0 in
  let at = ref from in
  let bits = { word = 0; left = 0 } in
  let y = ref top in
  while !y < bottom do
    let x = ref 0 in
    while !x < t.width && !at < until do
      if (not some) || bit bits s at then
        if (not only_small) && bit bits s at then (
          four_large t large s !at ~x:!x ~y:!y;
          at := !at + 4)
        else (
          one_small t small (u8 s !at) ~x:!x ~y:!y;
          incr at);
      x := !x + 4
    done;
    y := !y + 4
  done

let read_strip t books s ~from ~until ~top ~bottom =
  let at = ref from in
  while !at + 4 <= until do
    let kind = u16 s !at in
    let next = !at + Int.max 4 (u16 s (!at + 2)) in
    let until = Int.min until next and from = !at + 4 in
    (match kind land 0xf200 with
    | 0x2000 -> read_book books.large s ~kind ~from ~until
    | 0x2200 -> read_book books.small s ~kind ~from ~until
    | 0x3000 | 0x3200 -> read_blocks t books s ~kind ~from ~until ~top ~bottom
    | _ -> ());
    at := next
  done

let header = 10
let strip_header = 12

let read t s =
  let fresh = u8 s 0 land 1 = 1 in
  let count = u16 s 8 in
  let rec strip n ~at ~top ~above kept read =
    if n = count then List.rev read
    else
      let size = u16 s (at + 2) in
      let high = u16 s (at + 8) - u16 s (at + 4) in
      let own, kept =
        match kept with own :: kept -> (own, kept) | [] -> (empty (), [])
      in
      let books =
        match above with Some above when not fresh -> copy above | _ -> own
      in
      let until = Int.min (String.length s) (at + size) in
      read_strip t books s ~from:(at + strip_header) ~until ~top
        ~bottom:(Int.min t.height (top + high));
      strip (n + 1)
        ~at:(at + Int.max strip_header size)
        ~top:(top + high) ~above:(Some books) kept (books :: read)
  in
  let (_ : int) = u24 s 1 in
  t.strips <- strip 0 ~at:header ~top:0 ~above:None t.strips []

let next t s =
  match read t s with () -> Ok () | exception Damaged -> Error `Damaged
