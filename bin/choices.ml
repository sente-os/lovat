module Canvas = Picture.Canvas
module Banner = Picture.Banner

type look = {
  behind : Canvas.t;
  large : Banner.t;
  chosen : Banner.t;
  plain : Banner.t;
  pointer : Formats.Sprite.t option;
}

(* {1 Where its lines are} *)

let pitch look = Banner.height look.chosen + 8
let top look = Banner.height look.large + 40

(* Those that have room, round the one that is chosen. *)
let first_shown look ~size ~at count =
  let room = Int.max 1 ((snd size - top look - 20) / pitch look) in
  if count <= room then 0
  else Int.max 0 (Int.min (count - room) (at - (room / 2)))

let line_top look ~size ~at count n =
  let shown = first_shown look ~size ~at count in
  let free = snd size - top look - (Int.min count 99 * pitch look) in
  top look + Int.max 0 (free / 3) + ((n - shown) * pitch look)

let under look ~size ~at lines (x, y) =
  let count = List.length lines in
  let middle = fst size / 2 in
  List.find_index
    (fun (n, words) ->
      let half = (Banner.width look.chosen words / 2) + 10 in
      let from = line_top look ~size ~at count n in
      y >= from && y < from + pitch look && Int.abs (x - middle) <= half)
    (List.mapi (fun n line -> (n, line)) lines)

(* {1 Drawing it} *)

(* As large as covers it all, its middle in the middle. *)
let lay_whole picture canvas =
  let width = Canvas.width canvas and height = Canvas.height canvas in
  let wide = Canvas.width picture and high = Canvas.height picture in
  let scale =
    Float.max
      (float_of_int width /. float_of_int wide)
      (float_of_int height /. float_of_int high)
  in
  let places length own =
    Array.init length (fun n ->
        (own / 2)
        + Float.to_int (Float.floor (float_of_int (n - (length / 2)) /. scale)))
  in
  Canvas.paste_picked canvas ~from:picture ~x:0 ~y:0
    ~columns:(places width wide) ~rows:(places height high)

let lay_behind look canvas = lay_whole look.behind canvas

let title look canvas ~x ~y words =
  Banner.draw_middle canvas look.large ~x ~y words

let line look canvas ~x ~y words =
  Banner.draw_middle canvas look.plain ~x ~y words

let lay look canvas ~title:words ~at lines =
  let width = Canvas.width canvas and height = Canvas.height canvas in
  let x = width / 2 in
  title look canvas ~x ~y:20 words;
  let count = List.length lines in
  List.iteri
    (fun n words ->
      let y = line_top look ~size:(width, height) ~at count n in
      if y >= top look && y + pitch look <= height then
        Banner.draw_middle canvas
          (if n = at then look.chosen else look.plain)
          ~x ~y words)
    lines

let lay_pointer look canvas mouse =
  match (mouse, look.pointer) with
  | Some (x, y), Some pointer -> Canvas.lay_sprite canvas ~x ~y pointer
  | Some _, None | None, (Some _ | None) -> ()
