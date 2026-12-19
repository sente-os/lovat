module Place = Formats.Place
module Sprite = Formats.Sprite
module Volumes = Formats.Volumes

type figure = {
  at : Place.t;
  sprite : Sprite.t;
  dx : int;
  dy : int;
  mirrored : bool;
  beneath : bool;
}

type patch = { outline : Place.t list; colour : int }

type standing = {
  volume : Volumes.volume;
  shown : (Sprite.t * Volumes.tile) list;
}

type t = {
  volumes : Volumes.t;
  wad : Formats.Wad.t;
  map : Canvas.t;
  standing : standing list;
}

let of_map (volumes : Volumes.t) wad map =
  let shown (tile : Volumes.tile) =
    if tile.hidden then None
    else
      Option.map
        (fun sprite -> (sprite, tile))
        (Formats.Wad.find wad tile.picture)
  in
  let standing =
    List.map
      (fun (volume : Volumes.volume) ->
        { volume; shown = List.filter_map shown volume.tiles })
      (List.stable_sort Map.furthest_first volumes.volumes)
  in
  { volumes; wad; map; standing }

let make volumes wad = Result.map (of_map volumes wad) (Map.draw volumes wad)

let change t swaps =
  let same a b =
    String.equal (String.uppercase_ascii a) (String.uppercase_ascii b)
  in
  let changes (volume : Volumes.volume) =
    List.exists
      (fun (swap : Volumes.swap) -> same swap.volume volume.name)
      swaps
  in
  let where =
    List.concat_map
      (fun (volume : Volumes.volume) ->
        if changes volume then volume.tiles else [])
      t.volumes.volumes
  in
  let volumes = Volumes.swap t.volumes swaps in
  Result.map (of_map volumes t.wad)
    (Map.draw_changed t.map volumes t.wad ~where)

let map t = t.map

let overlaps (tile : Volumes.tile) ~left ~top ~width ~height =
  tile.x < left + width
  && left < tile.x + tile.width
  && tile.y < top + height
  && top < tile.y + tile.height

(* The map is drawn already, so only the figure's own pixels are touched, and
   what hides it is laid over them again. *)
let draw_figure t canvas ~x ~y figure =
  let width = Sprite.width figure.sprite in
  let height = Sprite.height figure.sprite in
  let foot_x, foot_y = Place.on_map figure.at in
  let left = foot_x + figure.dx and top = foot_y + figure.dy in
  let in_front =
    List.concat_map
      (fun { volume; shown } ->
        match
          List.filter
            (fun (_, tile) -> overlaps tile ~left ~top ~width ~height)
            shown
        with
        | [] -> []
        | near -> if Volumes.hides volume figure.at then near else [])
      t.standing
  in
  for row = 0 to height - 1 do
    for column = 0 to width - 1 do
      let from = if figure.mirrored then width - 1 - column else column in
      match Sprite.pixel figure.sprite ~x:from ~y:row with
      | Clear -> ()
      | (Half _ | Whole _) as pixel ->
          let map_x = left + column and map_y = top + row in
          let lay = Canvas.lay canvas ~x:(map_x - x) ~y:(map_y - y) in
          lay pixel;
          List.iter
            (fun (sprite, tile) ->
              lay (Map.pixel sprite tile ~x:map_x ~y:map_y))
            in_front
    done
  done

(* RGB565, all of its green. *)
let ring_colour = 0x07e0

(* Round on the ground, so as flat on the picture as the ground is. *)
let draw_ring canvas ~x ~y place =
  let foot_x, foot_y = Place.on_map place in
  let steps = 96 in
  for step = 0 to steps - 1 do
    let turn = 2. *. Float.pi *. float_of_int step /. float_of_int steps in
    let dot radius =
      Canvas.set canvas
        ~x:(foot_x - x + Float.to_int (Float.round (radius *. cos turn)))
        ~y:
          (foot_y - y + Float.to_int (Float.round (radius *. 0.643 *. sin turn)))
        ring_colour
    in
    dot 13.;
    dot 14.
  done

let draw_patch canvas ~x ~y { outline; colour } =
  let corner place =
    let map_x, map_y = Place.projected place in
    (map_x -. float_of_int x, map_y -. float_of_int y)
  in
  Canvas.mix_within canvas (List.map corner outline) colour

let draw t canvas ~x ~y ~patches ~rings figures =
  Canvas.copy_part ~from:t.map ~x ~y canvas;
  List.iter (draw_patch canvas ~x ~y) patches;
  List.iter (draw_ring canvas ~x ~y) rings;
  let in_view figure =
    let foot_x, foot_y = Place.on_map figure.at in
    let left = foot_x + figure.dx - x and top = foot_y + figure.dy - y in
    left < Canvas.width canvas
    && top < Canvas.height canvas
    && left + Sprite.width figure.sprite > 0
    && top + Sprite.height figure.sprite > 0
  in
  List.iter
    (draw_figure t canvas ~x ~y)
    (List.stable_sort
       (fun a b ->
         match Bool.compare b.beneath a.beneath with
         | 0 -> Float.compare a.at.y b.at.y
         | order -> order)
       (List.filter in_view figures))
