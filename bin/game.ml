module Animation = Formats.Animation
module Archive = Formats.Archive
module Canvas = Picture.Canvas
module Mission = Play.Mission
module Scene = Picture.Scene
module Ground = Play.Ground
module Led = Set.Make (Int)
module Wad = Formats.Wad
module Walk = Play.Walk
module Watch = Play.Watch
module Looks = Map.Make (String)

type look = { animation : Animation.t; pictures : Wad.t }

type t = {
  scene : Scene.t;
  looks : look Looks.t;
  ground : Ground.t;
  ones : Mission.one list;
  mission : Mission.t;  (** as it began *)
  desk : Desk.t;
  led : Led.t;  (** the commandos the player leads, by their place in [ones] *)
  shown : int option;  (** the guard whose view is shown, by his *)
  since_look : float;  (** ticks since the guards last looked, below 1 *)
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

let scene archive ~folder ~mission =
  let* volumes =
    in_archive archive (Printf.sprintf "DATOS/MISIONES/MAPA%04d.VOL" mission)
  in
  let* volumes =
    Result.map_error Formats.Volumes.error_to_string
      (Formats.Volumes.of_string volumes)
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
  let* pictures = wad bytes in
  Result.map_error
    (fun (`No_picture name) ->
      Printf.sprintf "the map's picture %s is missing" name)
    (Scene.make volumes pictures)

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
  let* looks =
    List.fold_left
      (fun looks (one : Mission.one) ->
        let* looks = looks in
        if String.equal one.animation "" || Looks.mem one.animation looks then
          Ok looks
        else
          let* look = look archive one.animation in
          Ok (Looks.add one.animation look looks))
      (Ok Looks.empty) mission.ones
  in
  Ok
    {
      scene;
      looks;
      ground;
      ones = mission.ones;
      mission;
      desk;
      led = Led.empty;
      shown = None;
      since_look = 0.;
    }

let width t = Canvas.width (Scene.map t.scene)
let height t = Canvas.height (Scene.map t.scene)

let start t =
  match List.find_opt (fun (one : Mission.one) -> Mission.ours one) t.ones with
  | Some one -> Formats.Place.on_map (Walk.at one.walk)
  | None -> (width t / 2, height t / 2)

let ticks_in_a_second = 20.

let walk_on ticks t =
  let on (one : Mission.one) = { one with walk = Walk.after ticks one.walk } in
  { t with ones = List.map on t.ones }

let look t =
  let men =
    List.filter_map
      (fun (one : Mission.one) ->
        if Mission.ours one then
          let lying =
            match one.gait with Crawling -> true | Walking | Running -> false
          in
          Some { Watch.at = Walk.at one.walk; lying }
        else None)
      t.ones
  in
  let guard (one : Mission.one) =
    let looked watch =
      let sees =
        Watch.sees t.ground watch ~at:(Walk.at one.walk)
          ~body:(Walk.angle one.walk)
      in
      Watch.look watch
        (Option.map (fun (man : Watch.seen) -> man.at) (List.find_opt sees men))
    in
    { one with watch = Option.map looked one.watch }
  in
  { t with ones = List.map guard t.ones }

(* The guards look at each whole tick, however long a frame was. *)
let rec pass ticks t =
  let left = 1. -. t.since_look in
  if ticks < left then
    { (walk_on ticks t) with since_look = t.since_look +. ticks }
  else pass (ticks -. left) { (look (walk_on left t)) with since_look = 0. }

let after seconds t = pass (seconds *. ticks_in_a_second) t

let figure t (one : Mission.one) =
  let ( let* ) = Option.bind in
  let* { animation; pictures } = Looks.find_opt one.animation t.looks in
  let named name = Animation.find animation name in
  let moves =
    match one.gait with
    | Walking -> "ANDAR"
    | Running -> "CORRE"
    | Crawling -> "ARRASTRARSE"
  in
  let* sequence, frame =
    match named moves with
    | Some walking when Walk.moving one.walk && Animation.distance walking > 0.
      ->
        let part = Walk.walked one.walk /. Animation.distance walking in
        let frames = float_of_int (Animation.frames walking) in
        Some (walking, Float.to_int (part *. frames))
    | Some _ | None ->
        let still =
          let rest =
            match one.gait with
            | Crawling -> moves
            | Walking | Running -> "REPOSO"
          in
          match named rest with
          | Some rest -> Some rest
          | None -> Animation.first animation
        in
        Option.map (fun sequence -> (sequence, 0)) still
  in
  let* picture =
    Animation.picture sequence ~frame ~angle:(Walk.angle one.walk)
  in
  let* sprite = Wad.find pictures picture.name in
  Some
    {
      Scene.at = Walk.at one.walk;
      sprite;
      dx = picture.dx;
      dy = picture.dy;
      mirrored = picture.mirrored;
    }

let numbered t = List.mapi (fun n one -> (n, one)) t.ones

let ours t =
  List.filter (fun (_, (one : Mission.one)) -> Mission.ours one) (numbered t)

(* Whose face is at that place in the panel, where he is in the mission. *)
let of_face t number =
  Option.bind (List.nth_opt t.mission.knapsacks number) (fun (man, _) ->
      List.find_map
        (fun (n, (one : Mission.one)) ->
          if String.equal man one.name then Some n else None)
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

let panel t ~width ~height =
  let led =
    List.filter_map
      (fun (n, (one : Mission.one)) ->
        if Led.mem n t.led then Some one.name else None)
      (ours t)
  in
  Desk.panel t.desk t.mission ~led ~width ~height

let click_panel t = function
  | Picture.Panel.Face number ->
      Option.fold (of_face t number) ~none:t ~some:(choose t)
  | Item _ -> t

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
  let within (_, one) =
    match edges t one with
    | Some (its_left, its_top, its_right, its_bottom) ->
        its_left < right && left < its_right && its_top < bottom
        && top < its_bottom
    | None -> false
  in
  { t with led = Led.of_list (List.map fst (List.filter within (ours t))) }

(* Each of those who are led, in their order, as [f] of them all gives them. *)
let order f t =
  let is_led (n, _) = Led.mem n t.led in
  let told = f (List.map snd (List.filter is_led (numbered t))) in
  let rec put ones told =
    match (ones, told) with
    | (n, _) :: ones, new_one :: told when Led.mem n t.led ->
        new_one :: put ones told
    | (_, one) :: ones, _ -> one :: put ones told
    | [], _ -> []
  in
  { t with ones = put (numbered t) told }

let under t ones ~x ~y =
  let holds (_, one) =
    match edges t one with
    | Some (left, top, right, bottom) ->
        left <= x && x < right && top <= y && y < bottom
    | None -> false
  in
  let nearest_first (_, (a : Mission.one)) (_, (b : Mission.one)) =
    Float.compare (Walk.at b.walk).y (Walk.at a.walk).y
  in
  List.sort nearest_first (List.filter holds ones)

let click t ~x ~y ~double =
  match under t (ours t) ~x ~y with
  (* The first click of a double one has chosen him already. *)
  | (_ : int * Mission.one) :: _ when double -> t
  | (n, _) :: _ -> choose t n
  | [] ->
      let places = Ground.shown_at t.ground ~x ~y in
      order (Play.Order.go_together t.ground ~run:double places) t

let guards t =
  List.filter
    (fun (_, (one : Mission.one)) -> Option.is_some one.watch)
    (numbered t)

let view_of t number =
  let guard = List.filteri (fun n _ -> n = number - 1) (guards t) in
  { t with shown = List.find_map (fun (n, _) -> Some n) guard }

let show_view t ~x ~y =
  let shown =
    match (under t (guards t) ~x ~y, t.shown) with
    | (n, _) :: _, Some shown when n = shown -> None
    | (n, _) :: _, (Some _ | None) -> Some n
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
      (Watch.view t.ground watch ~at:(Walk.at one.walk)
         ~body:(Walk.angle one.walk))
  in
  let shown =
    Option.bind t.shown (fun shown ->
        List.find_opt (fun (n, _) -> n = shown) (numbered t))
  in
  match shown with
  | Some (_, ({ watch = Some watch; _ } as one)) -> patches one watch
  | Some (_, { watch = None; _ }) | None -> []

let lie_down t = order (List.map Play.Order.lie_down) t
let stand_up t = order (List.map Play.Order.stand_up) t

let draw t canvas ~x ~y =
  let rings =
    List.filter_map
      (fun (n, (one : Mission.one)) ->
        if Led.mem n t.led then Some (Walk.at one.walk) else None)
      (numbered t)
  in
  Scene.draw t.scene canvas ~x ~y ~patches:(view t) ~rings
    (List.filter_map (figure t) t.ones)
