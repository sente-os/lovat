module Animation = Formats.Animation
module Archive = Formats.Archive
module Canvas = Picture.Canvas
module Mission = Play.Mission
module Scene = Picture.Scene
module Ground = Play.Ground
module Led = Set.Make (Int)
module Wad = Formats.Wad
module Volumes = Formats.Volumes
module Walk = Play.Walk
module Watch = Play.Watch
module World = Play.World
module Looks = Map.Make (String)

type look = { animation : Animation.t; pictures : Wad.t }

type t = {
  whole : Scene.t;  (** the map as the mission begins *)
  scene : Scene.t;
  ruins : int;  (** how many changes of the map [scene] shows *)
  looks : look Looks.t;
  world : World.t;
  mission : Mission.t;  (** as it began *)
  desk : Desk.t;
  led : Led.t;  (** the commandos the player leads, by their numbers *)
  shown : int option;  (** the guard whose view is shown *)
}

let ( let* ) = Result.bind

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | contents -> Ok contents
  | exception Sys_error message -> Error message

let in_archive archive path =
  Option.to_result
    ~none:(Printf.sprintf "the game's archive has no %s" path)
    (Archive.find archive path)

(* The game's files are named in capitals, small letters or both, even within
   one folder, and Haiku tells them apart. *)
let rec in_folder folder = function
  | [] -> Ok folder
  | name :: rest -> (
      let same other =
        String.equal
          (String.uppercase_ascii other)
          (String.uppercase_ascii name)
      in
      match Sys.readdir folder with
      | exception Sys_error message -> Error message
      | names -> (
          match List.find_opt same (Array.to_list names) with
          | Some found -> in_folder (Filename.concat folder found) rest
          | None -> Error (Printf.sprintf "%s has no %s" folder name)))

let wad bytes = Result.map_error Wad.error_to_string (Wad.of_string bytes)

let missing =
  Result.map_error (fun (`No_picture name) ->
      Printf.sprintf "the map's picture %s is missing" name)

let scene archive ~folder ~mission =
  let* volumes =
    in_archive archive (Printf.sprintf "DATOS/MISIONES/MAPA%04d.VOL" mission)
  in
  let* volumes =
    Result.map_error Volumes.error_to_string (Volumes.of_string volumes)
  in
  let pictures =
    Printf.sprintf "DATOS/RECURSOS/BMPS/MAP/FASE%04d.WAD" mission
  in
  let* bytes =
    match Archive.find archive pictures with
    | Some bytes -> Ok bytes
    | None ->
        Result.bind (in_folder folder (String.split_on_char '/' pictures)) read
  in
  let* tiles = wad bytes in
  missing (Scene.make volumes tiles)

let ground archive ~mission =
  let* sectors =
    in_archive archive (Printf.sprintf "DATOS/MISIONES/MAPA%04d.SEC" mission)
  in
  Result.map Ground.of_sectors
    (Result.map_error Formats.Sectors.error_to_string
       (Formats.Sectors.of_string sectors))

(* The demo's scripts are packed, in a way not yet known; its maps are shown
   with nobody on them. *)
let packed script = String.starts_with ~prefix:"SAVB" script

let people archive ~mission =
  let* script =
    in_archive archive (Printf.sprintf "DATOS/MISIONES/MAPA%04d.MIS" mission)
  in
  if packed script then (
    prerr_endline
      "commandos: the demo's missions are packed: the map is shown empty";
    Ok { Mission.ones = []; objectives = []; knapsacks = [] })
  else
    let macro name =
      Archive.find archive (Printf.sprintf "DATOS/MISIONES/%s.MAC" name)
    in
    Result.map_error Mission.error_to_string (Mission.of_string ~macro script)

let look archive name =
  let file extension =
    in_archive archive
      (Printf.sprintf "DATOS/RECURSOS/ELEM/%s.%s" name extension)
  in
  let* animation = file "ANM" in
  let* animation =
    Result.map_error
      (fun error -> name ^ ": " ^ Animation.error_to_string error)
      (Animation.of_string animation)
  in
  let* pictures = file "WAD" in
  let* pictures = wad pictures in
  Ok { animation; pictures }

let blast_look = "EXPLOS1"

let load ~folder ~mission =
  let* path = in_folder folder [ "WARGAME.DIR" ] in
  let* bytes = read path in
  let* archive =
    Result.map_error Archive.error_to_string (Archive.of_string bytes)
  in
  let* scene = scene archive ~folder ~mission in
  let* ground = ground archive ~mission in
  let* mission = people archive ~mission in
  let* desk =
    Desk.load mission ~wad:(fun path ->
        let* bytes = in_archive archive path in
        wad bytes)
  in
  let names =
    List.map (fun (one : Mission.one) -> one.animation) mission.ones
  in
  let has_decoy =
    List.exists
      (fun (_, items) ->
        List.exists
          (fun (item : Mission.item) -> String.equal item.kind "IT_SEGNUELO")
          items)
      mission.knapsacks
  in
  let names = if has_decoy then "SEGNUELO" :: names else names in
  let* looks =
    List.fold_left
      (fun looks name ->
        let* looks = looks in
        if String.equal name "" || Looks.mem name looks then Ok looks
        else
          let* look = look archive name in
          Ok (Looks.add name look looks))
      (Ok Looks.empty) (blast_look :: names)
  in
  Ok
    ( {
        whole = scene;
        scene;
        ruins = 0;
        looks;
        world =
          World.make ground ~objectives:mission.objectives
            ~knapsacks:mission.knapsacks mission.ones;
        mission;
        desk;
        led = Led.empty;
        shown = None;
      },
      archive )

let again t =
  {
    t with
    scene = t.whole;
    ruins = 0;
    world =
      World.make (World.ground t.world) ~objectives:t.mission.objectives
        ~knapsacks:t.mission.knapsacks t.mission.ones;
    led = Led.empty;
    shown = None;
  }

let width t = Canvas.width (Scene.map t.scene)
let height t = Canvas.height (Scene.map t.scene)
let outcome t = World.outcome t.world
let cues t = World.cues t.world
let is_ours (person : World.person) = Mission.ours person.one

let ours t =
  List.filter
    (fun (person : World.person) -> is_ours person && person.alive)
    (World.people t.world)

let led t =
  List.filter
    (fun (person : World.person) -> Led.mem person.number t.led)
    (ours t)

let place (person : World.person) = Walk.at person.one.walk

let start t =
  match ours t with
  | person :: _ -> Formats.Place.on_map (place person)
  | [] -> (width t / 2, height t / 2)

let ticks_in_a_second = 20.

(* A map that cannot be drawn changed stays as it was, and says so once. *)
let changed t =
  let ruins = World.ruins t.world in
  let count = List.length ruins in
  if count = t.ruins then t
  else
    match missing (Scene.change t.whole ruins) with
    | Ok scene -> { t with scene; ruins = count }
    | Error message ->
        prerr_endline ("commandos: " ^ message);
        { t with ruins = count }

let after seconds t =
  changed { t with world = World.after (seconds *. ticks_in_a_second) t.world }

let drawn t name ~at ~angle ~beneath choose =
  let ( let* ) = Option.bind in
  let* { animation; pictures } = Looks.find_opt name t.looks in
  let* sequence, frame = choose animation in
  let* picture = Animation.picture sequence ~frame ~angle in
  let* sprite = Wad.find pictures picture.name in
  Some
    {
      Scene.at;
      sprite;
      dx = picture.dx;
      dy = picture.dy;
      mirrored = picture.mirrored;
      beneath;
    }

let figure t (person : World.person) =
  let beneath =
    match person.one.role with
    | Boat _ -> true
    | Commando | Soldier _ -> not person.alive
    | Barrel | Station _ | Decoy | Scenery -> false
  in
  drawn t person.one.animation ~at:(place person)
    ~angle:(Walk.angle person.one.walk) ~beneath (fun animation ->
      Play.Pose.of_person animation person)

let blast t (blast : World.blast) =
  drawn t blast_look ~at:blast.at ~angle:0. ~beneath:false (fun animation ->
      Option.bind (Animation.first animation) (fun sequence ->
          let part = blast.since /. Animation.ticks sequence in
          if part < 1. then
            let frames = float_of_int (Animation.frames sequence) in
            Some (sequence, Float.to_int (part *. frames))
          else None))

(* Whose face is at that place in the panel. *)
let of_face t number =
  Option.bind (List.nth_opt t.mission.knapsacks number) (fun (man, _) ->
      List.find_map
        (fun (person : World.person) ->
          if String.equal man person.one.name then Some person.number else None)
        (ours t))

let lead t number =
  let one = if number > 0 then of_face t (number - 1) else None in
  { t with led = Option.fold one ~none:Led.empty ~some:Led.singleton }

(* Alone, or nobody where he was led. *)
let choose t n =
  {
    t with
    led = (if Led.mem n t.led then Led.remove n t.led else Led.singleton n);
  }

(* Each of those who are led is told the same. *)
let order f t =
  {
    t with
    world =
      List.fold_left
        (fun world (person : World.person) -> f world person.number)
        t.world (led t);
  }

(* {1 What they have in hand} *)

(* What all of those who are led hold. *)
let tool t =
  match led t with
  | [] -> None
  | first :: rest ->
      let same (person : World.person) =
        Option.equal String.equal person.tool first.tool
      in
      if List.for_all same rest then first.tool else None

let men t =
  List.filter_map
    (fun (person : World.person) ->
      if is_ours person then
        Some
          {
            Desk.name = person.one.name;
            health = person.health;
            led = person.alive && Led.mem person.number t.led;
            things = person.things;
          }
      else None)
    (World.people t.world)

let panel t ~width ~height =
  Desk.panel t.desk t.mission ~men:(men t) ~tool:(tool t) ~width ~height

let put_away t = order (fun world n -> World.take world n None) t

let take_item t kind =
  if Option.equal String.equal (tool t) (Some kind) then put_away t
  else order (fun world n -> World.take world n (Some kind)) t

let items t = Desk.items t.desk t.mission ~men:(men t)

let take t kinds =
  let items = items t in
  let there kind = List.exists (String.equal kind) items in
  Option.fold (List.find_opt there kinds) ~none:t ~some:(take_item t)

let click_panel t = function
  | Picture.Panel.Face number ->
      Option.fold (of_face t number) ~none:t ~some:(choose t)
  | Item number ->
      Option.fold (List.nth_opt (items t) number) ~none:t ~some:(take_item t)

(* {1 What is clicked on} *)

(* The edges of the picture one is drawn with, on the map. *)
let edges t one =
  Option.map
    (fun (figure : Scene.figure) ->
      let foot_x, foot_y = Formats.Place.on_map figure.at in
      let left = foot_x + figure.dx and top = foot_y + figure.dy in
      ( left,
        top,
        left + Formats.Sprite.width figure.sprite,
        top + Formats.Sprite.height figure.sprite ))
    (figure t one)

let lead_within t ~left ~top ~right ~bottom =
  let within person =
    match edges t person with
    | Some (its_left, its_top, its_right, its_bottom) ->
        its_left < right && left < its_right && its_top < bottom
        && top < its_bottom
    | None -> false
  in
  let number (person : World.person) = person.number in
  { t with led = Led.of_list (List.map number (List.filter within (ours t))) }

let under t people ~x ~y =
  let holds person =
    match edges t person with
    | Some (left, top, right, bottom) ->
        left <= x && x < right && top <= y && y < bottom
    | None -> false
  in
  let nearest_first a b = Float.compare (place b).y (place a).y in
  List.sort nearest_first (List.filter holds people)

type aim =
  | Man of int  (** of the player's, to be led *)
  | Target of { number : int; reached : bool }
      (** for what is in hand; a gun may not reach it *)
  | Boat_at of int
  | Ground_there
  | Nothing

(* What each thing is used on. *)
let is_for kind (person : World.person) =
  match (kind, person.one.role) with
  | "IT_CUCHILLO", Soldier _ -> person.alive
  | "IT_MANO", Soldier _ -> not person.alive
  | "IT_MANO", (Barrel | Decoy) -> true
  | "IT_BOTIQUIN", Commando -> person.alive && person.health < 1.
  | ("IT_PISTOLA" | "IT_METRALLETA" | "IT_ARPON"), (Soldier _ | Barrel) ->
      person.alive
  | _, (Commando | Soldier _ | Barrel | Station _ | Boat _ | Decoy | Scenery) ->
      false

let is_gun = function
  | "IT_PISTOLA" | "IT_METRALLETA" | "IT_ARPON" -> true
  | _ -> false

let aim t ~x ~y =
  let people = World.people t.world in
  let first keep =
    match under t (List.filter keep people) ~x ~y with
    | person :: _ -> Some person.number
    | [] -> None
  in
  let chosen = tool t and men = led t in
  let target =
    Option.bind chosen (fun kind ->
        Option.map
          (fun number ->
            let hits (man : World.person) =
              match World.aims t.world man.number ~at:number with
              | Some `No -> false
              | Some `Yes | None -> true
            in
            Target { number; reached = List.exists hits men })
          (first (is_for kind)))
  in
  let otherwise next found =
    match found with Some _ -> found | None -> next ()
  in
  (* Whoever sits in a boat is in the way of a click on it. *)
  let boarding =
    List.exists (fun (person : World.person) -> not person.aboard) men
  in
  let man () =
    Option.map
      (fun number -> Man number)
      (first (fun person ->
           is_ours person && person.alive && not (boarding && person.aboard)))
  in
  let boat () =
    if List.is_empty men then None
    else
      Option.map
        (fun number -> Boat_at number)
        (first (fun person ->
             match person.one.role with
             | Boat _ -> true
             | Commando | Soldier _ | Barrel | Station _ | Decoy | Scenery ->
                 false))
  in
  let found = target |> otherwise man |> otherwise boat in
  match found with
  | Some aim -> aim
  | None ->
      if List.is_empty men || Option.fold chosen ~none:false ~some:is_gun then
        Nothing
      else Ground_there

let click t ~x ~y ~double =
  match aim t ~x ~y with
  (* The first click of a double one has chosen him already. *)
  | Man (_ : int) when double -> t
  | Man number -> choose t number
  | Target { number; reached = _ } ->
      order (fun world n -> World.use world n ~on:number ~run:double) t
  | Boat_at boat ->
      order (fun world n -> World.embark world n ~boat ~run:double) t
  | Nothing -> t
  | Ground_there ->
      let ground = World.ground t.world in
      let numbers = List.map (fun (p : World.person) -> p.number) (led t) in
      {
        t with
        world =
          World.go t.world numbers ~run:double
            ?water:(Ground.water_at ground ~x ~y)
            (Ground.shown_at ground ~x ~y);
      }

(* The sight is green, and red on what it would hit. *)
let pointer t ~x ~y =
  let picture =
    match (tool t, aim t ~x ~y) with
    | (Some _ | None), Man _ | None, _ -> None
    | Some kind, Target { reached = true; _ } when is_gun kind ->
        Some "C_MIRA2.RLE"
    | Some kind, Target { reached = false; _ } when is_gun kind ->
        Some "C_NMIRA2.RLE"
    | Some kind, (Nothing | Boat_at _ | Ground_there | Target _)
      when is_gun kind ->
        Some "C_MIRA1.RLE"
    | Some "IT_CUCHILLO", Target _ -> Some "C_FACA.RLE"
    | Some "IT_CUCHILLO", (Nothing | Boat_at _ | Ground_there) ->
        Some "C_NFACA.RLE"
    | Some "IT_BOTIQUIN", _ -> Some "C_MEDIC.RLE"
    | Some "IT_MANO", Target _ -> Some "C_MANO1.RLE"
    | Some "IT_MANO", (Nothing | Boat_at _ | Ground_there) -> Some "C_NMANO.RLE"
    | Some _, (Nothing | Boat_at _ | Ground_there | Target _) -> None
  in
  let sprite = Option.bind picture (Desk.pointer t.desk) in
  match sprite with
  | Some sprite ->
      let half side = side / 2 in
      Some
        ( sprite,
          half (Formats.Sprite.width sprite),
          half (Formats.Sprite.height sprite) )
  | None ->
      Option.map
        (fun sprite -> (sprite, 0, 0))
        (Desk.pointer t.desk "C_FLECHA.RLE")

(* {1 What the guards see} *)

let guards t =
  List.filter
    (fun (person : World.person) ->
      person.alive && Option.is_some person.one.watch)
    (World.people t.world)

let view_of t number =
  let shown =
    Option.map
      (fun (person : World.person) -> person.number)
      (if number > 0 then List.nth_opt (guards t) (number - 1) else None)
  in
  { t with shown }

let show_view t ~x ~y =
  let shown =
    match (under t (guards t) ~x ~y, t.shown) with
    | person :: _, Some shown when person.number = shown -> None
    | person :: _, (Some _ | None) -> Some person.number
    | [], (Some _ | None) -> None
  in
  { t with shown }

(* RGB565: full and half green, full and half red. *)
let view_colour ~watching ~near =
  match (watching, near) with
  | false, true -> 0x07e0
  | false, false -> 0x03e0
  | true, true -> 0xf800
  | true, false -> 0x7800

let view t =
  let patches (one : Mission.one) watch =
    let watching = Watch.watching watch in
    List.map
      (fun ({ outline; near } : Watch.patch) ->
        { Scene.outline; colour = view_colour ~watching ~near })
      (Watch.view (World.ground t.world) watch ~at:(Walk.at one.walk)
         ~body:(Walk.angle one.walk))
  in
  let shown =
    Option.bind t.shown (fun shown ->
        List.find_opt
          (fun (person : World.person) -> person.number = shown)
          (guards t))
  in
  match shown with
  | Some { one = { watch = Some watch; _ } as one; _ } -> patches one watch
  | Some { one = { watch = None; _ }; _ } | None -> []

let lie_down t = order World.lie_down t
let stand_up t = order World.stand_up t

let draw t canvas ~x ~y =
  Scene.draw t.scene canvas ~x ~y ~patches:(view t)
    ~rings:(List.map place (led t))
    (List.filter_map (figure t) (World.people t.world)
    @ List.filter_map (blast t) (World.blasts t.world))
