module Sprite = Formats.Sprite
module Volumes = Formats.Volumes

(* A tile wider or higher than its picture repeats it. *)
let wrapped n size =
  let r = n mod size in
  if r < 0 then r + size else r

let draw_tile canvas sprite (tile : Volumes.tile) =
  let width = Sprite.width sprite and height = Sprite.height sprite in
  (* The whole picture is turned, and the tile's part then taken from it. *)
  let source ~from ~size ~turned n =
    let at = wrapped (from + n) size in
    if turned then size - 1 - at else at
  in
  for row = 0 to tile.height - 1 do
    let from_y =
      source ~from:tile.from_y ~size:height ~turned:tile.flipped row
    in
    for column = 0 to tile.width - 1 do
      let from_x =
        source ~from:tile.from_x ~size:width ~turned:tile.mirrored column
      in
      let x = tile.x + column and y = tile.y + row in
      match Sprite.pixel sprite ~x:from_x ~y:from_y with
      | Clear -> ()
      | Half colour -> Canvas.mix canvas ~x ~y colour
      | Whole colour ->
          if tile.light then Canvas.mix canvas ~x ~y colour
          else Canvas.set canvas ~x ~y colour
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
