module Volumes = Formats.Volumes

(* [CASA03A] and [CASA03B] are one house, and [CASA03EXP1] is where it burns. *)
let house name =
  let name = String.uppercase_ascii name in
  let prefix = "CASA" in
  if
    (not (String.starts_with ~prefix name))
    || String.ends_with ~suffix:"EXP1" name
  then None
  else
    let digit n =
      match name.[n] with '0' .. '9' -> true | (_ : char) -> false
    in
    let rec past n =
      if n < String.length name && digit n then past (n + 1) else n
    in
    let first = String.length prefix in
    let last = past first in
    if last > first then Some (String.sub name 0 last) else None

(* Its sides, from [x] and [y]. *)
let walls ~x ~y (volume : Volumes.volume) =
  let from_there (across, down) =
    (float_of_int (volume.x + across) -. x, float_of_int (volume.y + down) -. y)
  in
  match volume.outline with
  | Corners corners -> List.map from_there corners
  | Round radius ->
      List.init 8 (fun n ->
          let turn = float_of_int n *. Float.pi /. 4. in
          let off of_ = Float.to_int (float_of_int radius *. of_ turn) in
          from_there (off cos, off sin))

(* How long it burns, the original's program says, and what blows it up. *)
let building (first : Volumes.volume) volumes ~name ~strong ~ruin =
  let x = float_of_int first.x and y = float_of_int first.y in
  {
    Mission.name;
    animation = "";
    role =
      Station
        {
          shape = Walls (List.map (walls ~x ~y) volumes);
          radius = 100.;
          damage = 0;
          lasts = 50;
          ruin;
          falls_to =
            (if strong then [ By_bomb ]
             else [ By_bomb; By_little; By_shell; By_vehicle ]);
          blast = By_house;
          sends = None;
          after = None;
          relays = None;
        };
    gait = Walking;
    run = 0.;
    walk =
      Walk.standing
        { Formats.Place.x; y; z = float_of_int first.bottom }
        ~angle:0.;
    watch = None;
    holds = [];
    rounds = [];
    disguise = None;
    skills = [];
    duty = Mission.at_large;
    captive = false;
    job = None;
    tip = None;
    picked = None;
  }

let add (map : Volumes.t) (mission : Mission.t) =
  let same a b =
    String.equal (String.uppercase_ascii a) (String.uppercase_ascii b)
  in
  let ruined (one : Mission.one) =
    match one.role with
    | Station { ruin; _ } ->
        List.map (fun (swap : Volumes.swap) -> swap.volume) ruin
    | Commando | Soldier _ | Barrel | Vehicle _ | House _ | Decoy | Thing _
    | Dog _ | Device _ | Wagon _ | Scenery ->
        []
  in
  let spoken_for = List.concat_map ruined mission.ones in
  let free name = not (List.exists (same name) spoken_for) in
  let named name =
    List.filter
      (fun (volume : Volumes.volume) -> same name volume.name)
      map.volumes
  in
  let strong names =
    List.exists (fun name -> List.exists (same name) mission.strong) names
  in
  let make volumes ~known ~swaps =
    match volumes with
    | [] -> None
    | (first : Volumes.volume) :: _ ->
        let names =
          List.map (fun (volume : Volumes.volume) -> volume.name) volumes
        in
        if not (List.for_all free names) then None
        else
          Some
            (building first volumes
               ~name:(String.uppercase_ascii first.name)
               ~strong:(strong (known :: names))
               ~ruin:swaps)
  in
  let names =
    List.sort_uniq String.compare
      (List.filter_map
         (fun (volume : Volumes.volume) -> house volume.name)
         map.volumes)
  in
  let added (swap : Volumes.swap) =
    make (named swap.volume) ~known:swap.volume ~swaps:[ swap ]
  in
  let of_the_map name =
    let volumes =
      List.sort
        (fun (a : Volumes.volume) (b : Volumes.volume) ->
          String.compare a.name b.name)
        (List.filter
           (fun (volume : Volumes.volume) ->
             Option.equal String.equal (house volume.name) (Some name))
           map.volumes)
    in
    make volumes ~known:name
      ~swaps:
        (List.map
           (fun (volume : Volumes.volume) ->
             { Volumes.volume = volume.name; pictures = []; only = None })
           volumes)
  in
  {
    mission with
    ones =
      mission.ones
      @ List.filter_map added mission.falls
      @ List.filter_map of_the_map names;
  }
