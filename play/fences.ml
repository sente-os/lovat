module Volumes = Formats.Volumes
module Polygons = Formats.Polygons

(* The two pictures of a whole panel, one for each way a fence runs, and the one
   with a hole, which is drawn for the first. *)
let rising = "ALAM0000.RLE"
let falling = "ALAM0001.RLE"
let holed = "ALMR0000.RLE"

(* Where the hole meets the ground in it, measured on the picture. *)
let hole_x = 47
let hole_y = 108

let panel (volume : Volumes.volume) (tile : Volumes.tile) ~mirrored =
  let across = if mirrored then tile.width - hole_x else hole_x in
  let foot = Formats.Place.on_ground (tile.x + across, tile.y + hole_y) in
  {
    Mission.name = "";
    animation = "";
    role =
      Device
        {
          does =
            Fence
              {
                part = (foot.x, foot.y);
                change =
                  {
                    volume = volume.name;
                    pictures = [ (tile.picture, Some holed) ];
                    only = Some { x = tile.x; y = tile.y; mirrored };
                  };
              };
          explodes = None;
          slide = None;
        };
    gait = Walking;
    run = 0.;
    walk = Walk.standing foot ~angle:0.;
    watch = None;
    holds = [];
    rounds = [];
    disguise = None;
    skills = [];
    duty = Mission.at_large;
    captive = false;
    job = None;
    tip = None;
    picked = Some (-across, -hole_y, tile.width, tile.height);
  }

let add (map : Volumes.t) polygons (mission : Mission.t) =
  let cuttable = List.filter (fun (p : Polygons.t) -> p.kind = 1) polygons in
  let same a b = String.equal (String.uppercase_ascii a) b in
  let of_tile volume (tile : Volumes.tile) =
    let mirrored = same tile.picture falling in
    if not (mirrored || same tile.picture rising) then None
    else
      let one = panel volume tile ~mirrored in
      let x, y = Formats.Place.on_map (Walk.at one.walk) in
      if List.exists (fun part -> Polygons.holds part (x, y - 5)) cuttable then
        Some one
      else None
  in
  let panels =
    if List.is_empty cuttable then []
    else
      List.concat_map
        (fun (volume : Volumes.volume) ->
          List.filter_map (of_tile volume) volume.tiles)
        map.volumes
  in
  { mission with ones = mission.ones @ panels }
