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

let draw_tile canvas sprite (tile : Volumes.tile) =
  for y = tile.y to tile.y + tile.height - 1 do
    for x = tile.x to tile.x + tile.width - 1 do
      Canvas.lay canvas ~x ~y (pixel sprite tile ~x ~y)
    done
  done

let hidden (tile : Volumes.tile) = String.starts_with ~prefix:"-" tile.picture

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

let draw (map : Volumes.t) wad =
  let canvas = Canvas.create ~width:map.width ~height:map.height in
  let tiles =
    List.concat_map
      (fun (volume : Volumes.volume) -> volume.tiles)
      (List.stable_sort furthest_first map.volumes)
  in
  let rec draw_all = function
    | [] -> Ok canvas
    | tile :: rest when hidden tile -> draw_all rest
    | (tile : Volumes.tile) :: rest -> (
        match Formats.Wad.find wad tile.picture with
        | None -> Error (`No_picture tile.picture)
        | Some sprite ->
            draw_tile canvas sprite tile;
            draw_all rest)
  in
  draw_all tiles
