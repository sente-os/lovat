module Sprite = Formats.Sprite
module Volumes = Formats.Volumes

(* A tile wider or higher than its picture repeats it. *)
let wrapped n size =
  let r = n mod size in
  if r < 0 then r + size else r

let pixel sprite (tile : Volumes.tile) ~x ~y =
  let column = x - tile.x and row = y - tile.y in
  if column < 0 || column >= tile.width || row < 0 || row >= tile.height then
    Sprite.Clear
  else
    (* The whole picture is turned, and the tile's part then taken from it. *)
    let source ~from ~size ~turned n =
      let at = wrapped (from + n) size in
      if turned then size - 1 - at else at
    in
    match
      Sprite.pixel sprite
        ~x:
          (source ~from:tile.from_x ~size:(Sprite.width sprite)
             ~turned:tile.mirrored column)
        ~y:
          (source ~from:tile.from_y ~size:(Sprite.height sprite)
             ~turned:tile.flipped row)
    with
    | Whole colour when tile.light -> Half colour
    | (Clear | Half _ | Whole _) as pixel -> pixel

type area = { left : int; top : int; right : int; bottom : int }

let draw_tile canvas sprite (tile : Volumes.tile) ~within =
  for
    y = Int.max within.top tile.y
    to Int.min within.bottom (tile.y + tile.height) - 1
  do
    for
      x = Int.max within.left tile.x
      to Int.min within.right (tile.x + tile.width) - 1
    do
      Canvas.lay canvas ~x ~y (pixel sprite tile ~x ~y)
    done
  done

(* The file's order is no order to draw in. The ground and the water are below
   zero, the lowest the furthest; what lies flat, as a shadow, is on them; the
   rest stands, and hides what is behind it or below it. *)
let furthest_first (a : Volumes.volume) (b : Volumes.volume) =
  let layer (volume : Volumes.volume) =
    if volume.bottom < 0 then (0, volume.bottom)
    else if volume.height = 0 then (1, volume.y)
    else (2, volume.y + volume.bottom)
  in
  let layer_a, depth_a = layer a and layer_b, depth_b = layer b in
  match Int.compare layer_a layer_b with
  | 0 -> Int.compare depth_a depth_b
  | order -> order

(* A script asks for what its ruin shows by its name without the dash, which the
   archive has with it. *)
let find wad name =
  match Formats.Wad.find wad name with
  | Some sprite -> Some sprite
  | None -> Formats.Wad.find wad ("-" ^ name)

(* With the names of the pictures it lacks. *)
let draw_within canvas (map : Volumes.t) wad ~within =
  let tiles =
    List.concat_map
      (fun (volume : Volumes.volume) ->
        List.filter (fun (tile : Volumes.tile) -> not tile.hidden) volume.tiles)
      (List.stable_sort furthest_first map.volumes)
  in
  List.filter_map
    (fun (tile : Volumes.tile) ->
      match find wad tile.picture with
      | None -> Some tile.picture
      | Some sprite ->
          draw_tile canvas sprite tile ~within;
          None)
    tiles

let draw (map : Volumes.t) wad =
  let canvas = Canvas.create ~width:map.width ~height:map.height in
  let within = { left = 0; top = 0; right = map.width; bottom = map.height } in
  match draw_within canvas map wad ~within with
  | [] -> Ok canvas
  | lacks :: _ -> Error (`No_picture lacks)

(* The game itself lacks some of those shown once something has gone, as one of
   mission 7's gun and the shadows of mission 17's rockets. *)
let draw_changed canvas map wad ~where =
  let width = Canvas.width canvas and height = Canvas.height canvas in
  let copy = Canvas.create ~width ~height in
  Canvas.copy_part ~from:canvas ~x:0 ~y:0 copy;
  let none = { left = width; top = height; right = 0; bottom = 0 } in
  let with_tile area (tile : Volumes.tile) =
    {
      left = Int.max 0 (Int.min area.left tile.x);
      top = Int.max 0 (Int.min area.top tile.y);
      right = Int.min width (Int.max area.right (tile.x + tile.width));
      bottom = Int.min height (Int.max area.bottom (tile.y + tile.height));
    }
  in
  let within = List.fold_left with_tile none where in
  for y = within.top to within.bottom - 1 do
    for x = within.left to within.right - 1 do
      Canvas.set copy ~x ~y 0
    done
  done;
  let (_ : string list) = draw_within copy map wad ~within in
  copy
