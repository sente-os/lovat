module Volumes = Formats.Volumes

let same a b =
  String.equal (String.uppercase_ascii a) (String.uppercase_ascii b)

(* The script names the picture alone, which a whole line of them may share. *)
let nearest (map : Volumes.t) (change : Volumes.swap) at =
  let x, y = Formats.Place.on_map at in
  let far (tile : Volumes.tile) =
    Float.hypot
      (float_of_int (tile.x + (tile.width / 2) - x))
      (float_of_int (tile.y + (tile.height / 2) - y))
  in
  let is_old (tile : Volumes.tile) =
    List.exists (fun (old, _) -> same old tile.picture) change.pictures
  in
  List.fold_left
    (fun found tile ->
      match found with
      | Some other when far other <= far tile -> found
      | Some _ | None -> Some tile)
    None
    (List.concat_map
       (fun (volume : Volumes.volume) ->
         if same volume.name change.volume then List.filter is_old volume.tiles
         else [])
       map.volumes)

let add map (mission : Mission.t) =
  let placed (one : Mission.one) =
    match one.role with
    | Device ({ does = Hollow { sends; change = Some change }; _ } as device) ->
        let only =
          Option.map
            (fun ({ x; y; mirrored; _ } : Volumes.tile) ->
              { Volumes.x; y; mirrored })
            (nearest map change (Walk.at one.walk))
        in
        let change = Some { change with only } in
        {
          one with
          role = Device { device with does = Hollow { sends; change } };
        }
    | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _
    | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
        one
  in
  { mission with ones = List.map placed mission.ones }
