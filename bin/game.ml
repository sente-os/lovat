module Animation = Formats.Animation
module Canvas = Picture.Canvas
module Mission = Play.Mission
module Scene = Picture.Scene
module Form = Play.Form
module Ground = Play.Ground
module Led = Set.Make (Int)
module Wad = Formats.Wad
module Volumes = Formats.Volumes
module Walk = Play.Walk
module Watch = Play.Watch
module World = Play.World
module Command = Play.Command
module Looks = Map.Make (String)
module Turned = Map.Make (Int)

type reach = Look | Film | Ask
type look = { animation : Animation.t; pictures : Wad.t }

(* With other players: their orders go by way of the host, and are not carried
   out here at once. *)
type together = {
  mine : int list;
  orders : Command.t list;  (** to be sent, the last first *)
  wants : int option;  (** a man the player clicked on who is not his *)
  awaits : int option;  (** who is to be led once he is *)
}

type t = {
  slides : Wad.t option;  (** the pictures of what slides, where any does *)
  whole : Scene.t;  (** the map as the mission begins *)
  scene : Scene.t;
  ruins : int;  (** how many changes of the map [scene] shows *)
  sunk : int;  (** how deep the ship in it is *)
  looks : look Looks.t;
  world : World.t;
  ground : Ground.t;  (** as it was when the mission began *)
  mission : Mission.t;  (** as it began *)
  desk : Desk.t;
  led : Led.t;  (** the commandos the player leads, by their numbers *)
  together : together option;
  cues : World.cue list;
  chosen : int list;  (** since the last {!after} *)
  said : (string * Play.Voice.line) list;
  shown : int option;  (** the guard whose view is shown *)
  followed : int option;  (** whom the player's view goes with *)
  reach : reach option;  (** what the next click on the map is for *)
  mark : (Formats.Place.t * bool) option;
      (** what the player wants to know who sees, and whether one has *)
  warns : bool;  (** the face flashes of one who is in danger *)
  held : (int * int) list;  (** who holds whom at gunpoint *)
  flashes : float Turned.t;  (** for how many ticks more each face does *)
  turned : float Turned.t;
      (** how far each commando's face has turned to the player, up to 1 *)
  clock : float;  (** in the original's ticks *)
}

let ( let* ) = Result.bind
let wad bytes = Result.map_error Wad.error_to_string (Wad.of_string bytes)

let missing =
  Result.map_error (fun (`No_picture name) ->
      Printf.sprintf "the map's picture %s is missing" name)

(* Some missions are played on the map of another. *)
let scene files ~number (mission : Mission.t) =
  let* volumes =
    Files.read files
      ("DATOS/MISIONES/"
      ^ Option.value mission.volumes
          ~default:(Printf.sprintf "MAPA%04d.VOL" number))
  in
  let* map =
    Result.map_error Volumes.error_to_string (Volumes.of_string volumes)
  in
  let pictures =
    Printf.sprintf "DATOS/RECURSOS/BMPS/MAP/%s.WAD"
      (Option.value mission.pictures
         ~default:(Printf.sprintf "FASE%04d" number))
  in
  let* bytes = Files.read files pictures in
  let* tiles = wad bytes in
  let* scene = missing (Scene.make map tiles) in
  Ok (map, scene)

let slides files ~number =
  match
    Files.find files
      (Printf.sprintf "DATOS/RECURSOS/BMPS/SPRITES/FASE%04d.WAD" number)
  with
  | None -> Ok None
  | Some bytes -> Result.map Option.some (wad bytes)

let fences files ~number =
  match
    Files.find files (Printf.sprintf "DATOS/MISIONES/MAPA%04d.POL" number)
  with
  | None -> Ok []
  | Some text ->
      Result.map_error Formats.Polygons.error_to_string
        (Formats.Polygons.of_string text)

let ground files ~number (mission : Mission.t) =
  let* sectors =
    Files.read files
      ("DATOS/MISIONES/"
      ^ Option.value mission.sectors
          ~default:(Printf.sprintf "MAPA%04d.SEC" number))
  in
  Result.map Ground.of_sectors
    (Result.map_error Formats.Sectors.error_to_string
       (Formats.Sectors.of_string sectors))

(* The demo's scripts are packed, in a way not yet known; its maps are shown
   with nobody on them. *)
let packed script = String.starts_with ~prefix:"SAVB" script

let people files ~mission =
  let* script =
    Files.read files (Printf.sprintf "DATOS/MISIONES/MAPA%04d.MIS" mission)
  in
  if packed script then (
    prerr_endline
      "lovat: the demo's missions are packed: the map is shown empty";
    Ok Mission.empty)
  else
    let macro name =
      Files.find files (Printf.sprintf "DATOS/MISIONES/%s.MAC" name)
    in
    Result.map_error Mission.error_to_string (Mission.of_string ~macro script)

let look files name =
  let file extension =
    Files.read files (Printf.sprintf "DATOS/RECURSOS/ELEM/%s.%s" name extension)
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
let flame_look = "FUEGO"
let crater_look = "BOQUETET"

let load files ~mission =
  let number = mission in
  let* mission = people files ~mission in
  let* map, scene = scene files ~number mission in
  let* fences = fences files ~number in
  let mission =
    Play.Fences.add map fences
      (Play.Sleepers.add map (Play.Houses.add map mission))
  in
  let* slides = slides files ~number in
  let* ground = ground files ~number mission in
  let* desk = Desk.load mission ~file:(Files.read files) in
  let rec pictures (one : Mission.one) =
    Option.to_list
      (Option.map
         (fun (disguise : Mission.disguise) -> disguise.look)
         one.disguise)
    @ (match one.role with
      | Vehicle { turret; fittings; _ } ->
          Option.fold turret ~none:[] ~some:(fun (gun : Mission.turret) ->
              [ gun.looks ])
          @ List.map (fun (one : Mission.fitting) -> one.looks) fittings
      | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          [])
    @ (one.animation :: List.concat_map pictures one.holds)
  in
  let names = List.concat_map pictures mission.ones in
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
          let* look = look files name in
          Ok (Looks.add name look looks))
      (Ok Looks.empty)
      ([ blast_look; flame_look; crater_look ] @ names)
  in
  Ok
    {
      slides;
      whole = scene;
      scene;
      ruins = 0;
      sunk = 0;
      looks;
      world =
        World.make ground ~objectives:mission.objectives
          ~knapsacks:mission.knapsacks ~mission mission.ones;
      ground;
      mission;
      desk;
      led = Led.empty;
      together = None;
      cues = [];
      chosen = [];
      said = [];
      shown = None;
      followed = None;
      reach = None;
      mark = None;
      warns = true;
      held = [];
      flashes = Turned.empty;
      turned = Turned.empty;
      clock = 0.;
    }

let again t =
  {
    t with
    scene = t.whole;
    ruins = 0;
    sunk = 0;
    world =
      World.make t.ground ~objectives:t.mission.objectives
        ~knapsacks:t.mission.knapsacks ~mission:t.mission t.mission.ones;
    led = Led.empty;
    chosen = [];
    said = [];
    shown = None;
    followed = None;
    reach = None;
    mark = None;
    held = [];
    flashes = Turned.empty;
    turned = Turned.empty;
  }

(* What the player chose to look at is not kept; whom they lead is. *)
let write t =
  Form.List
    [
      World.write t.world ~from:(again t).world;
      (Form.list Form.int).write (Led.elements t.led);
    ]

let read value t =
  match value with
  | Form.List [ world; led ] ->
      let t = again t in
      Option.bind (World.read world ~from:t.world) (fun world ->
          Option.map
            (fun led -> { t with world; led = Led.of_list led })
            ((Form.list Form.int).read led))
  | List _ | Word _ -> None

let width t = Canvas.width (Scene.map t.scene)
let height t = Canvas.height (Scene.map t.scene)
let outcome t = World.outcome t.world
let siren t = World.siren t.world
let merit t = World.merit t.world
let words t = Desk.text t.desk

(* A new line is written there as a stroke and an n. *)
let lines words =
  let after_stroke part =
    if String.starts_with ~prefix:"n" part then
      String.sub part 1 (String.length part - 1)
    else part
  in
  match String.split_on_char '\\' words with
  | [] -> []
  | first :: rest ->
      List.filter
        (fun line -> not (String.equal line ""))
        (List.map String.trim (first :: List.map after_stroke rest))

let why t = Option.fold (words t (World.why t.world)) ~none:[] ~some:lines
let cues t = t.cues
let said t = t.said

(* They are led now, and whoever was not before says so. The view lets go of
   whom it went with. *)
let leading t led =
  let led, together =
    match t.together with
    | None -> (led, None)
    | Some together ->
        let mine, others =
          Led.partition (fun n -> List.exists (Int.equal n) together.mine) led
        in
        let wants =
          if Led.cardinal others = 1 then Led.choose_opt others else None
        in
        (mine, Some { together with wants })
  in
  let t = { t with together } in
  let news = Led.elements (Led.diff led t.led) in
  let followed = if Led.is_empty led then t.followed else None in
  { t with led; followed; chosen = t.chosen @ news }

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
  (* Whoever is led, in a game that is taken up again. *)
  match (led t, t.mission.start, ours t) with
  | person :: _, _, _ -> Formats.Place.on_map (place person)
  | [], Some start, _ -> start
  | [], None, person :: _ -> Formats.Place.on_map (place person)
  | [], None, [] -> (width t / 2, height t / 2)

let intro t = t.mission.intro

let place_of t name =
  Option.map
    (fun (person : World.person) -> Formats.Place.on_map (place person))
    (List.find_opt
       (fun (person : World.person) -> String.equal person.one.name name)
       (World.people t.world))

let ticks_in_a_second = 20.

let changed t =
  let was = t.sunk in
  let ruins = World.ruins t.world in
  let count = List.length ruins in
  let parts, deep = Option.value (World.sunk t.world) ~default:([], 0) in
  let t = { t with sunk = deep } in
  if count = t.ruins && deep = was then t
  else
    let scene = Scene.change t.whole ruins ~sunk:(parts, deep) in
    { t with scene; ruins = count }

(* A guess. *)
let ticks_to_turn = 7.

let turn ticks t =
  let turned =
    List.fold_left
      (fun turned (person : World.person) ->
        let n = person.number in
        let now = Option.value (Turned.find_opt n turned) ~default:0. in
        let step = ticks /. ticks_to_turn in
        Turned.add n
          (if Led.mem n t.led then Float.min 1. (now +. step)
           else Float.max 0. (now -. step))
          turned)
      t.turned (ours t)
  in
  { t with turned }

(* {2 What the player is shown unasked} *)

let holding world =
  List.filter_map
    (fun (person : World.person) ->
      Option.map (fun whom -> (person.number, whom)) person.aims_at)
    (World.people world)

(* The view of whoever has seen a man of the player's is shown, one of them at a
   time. *)
let show_who_holds t =
  let held = holding t.world in
  let is_new (guard, whom) =
    not (List.exists (fun (g, w) -> g = guard && w = whom) t.held)
  in
  match List.find_opt is_new held with
  | Some (guard, _) -> { t with held; shown = Some guard }
  | None -> { t with held }

(* And of the first whose eye passes over the mark. *)
let show_who_sees_mark t =
  match t.mark with
  | Some (at, false) -> (
      let sees (person : World.person) =
        person.alive
        && Option.is_some person.one.watch
        && World.sees t.world person.number at
      in
      match List.find_opt sees (World.people t.world) with
      | Some guard ->
          { t with mark = Some (at, true); shown = Some guard.number }
      | None -> t)
  | Some (_, true) | None -> t

(* How long a face flashes, and how long each flash is. Guesses. *)
let flash_lasts = 34.
let flash = 5.

(* [before] is how the world was. A face flashes when he is hurt, and when a
   soldier begins to hold him at gunpoint. *)
let flashing ticks ~before t =
  let was = ours { t with world = before } in
  let in_danger (man : World.person) =
    List.exists (fun (_, whom) -> whom = man.number) t.held
    && not (List.exists (fun (_, whom) -> whom = man.number) (holding before))
    || List.exists
         (fun (old : World.person) ->
           old.number = man.number && man.health < old.health)
         was
  in
  let left = Turned.map (fun left -> left -. ticks) t.flashes in
  let flashes =
    List.fold_left
      (fun flashes (man : World.person) ->
        if in_danger man then Turned.add man.number flash_lasts flashes
        else flashes)
      (Turned.filter (fun _ left -> left > 0.) left)
      (ours t)
  in
  { t with flashes }

let flashes t n =
  t.warns
  && Option.fold (Turned.find_opt n t.flashes) ~none:false ~some:(fun left ->
      Float.to_int (left /. flash) mod 2 = 0)

let prefer t ~halts ~warns =
  match t.together with
  | None -> { t with warns; world = World.submitting t.world halts }
  | Some _ -> { t with warns }

let goes_on t ~seconds ~world ~cues ~said =
  let ticks = seconds *. ticks_in_a_second in
  let chosen = List.map (fun n -> (n, Play.Voice.Chosen)) t.chosen in
  let by_name (n, line) =
    Option.map
      (fun (person : World.person) -> (person.one.name, line))
      (List.find_opt
         (fun (person : World.person) -> person.number = n)
         (World.people world))
  in
  let said = List.filter_map by_name (chosen @ said) in
  let before = t.world in
  { t with world; cues; said; chosen = []; clock = t.clock +. ticks }
  |> turn ticks |> show_who_holds |> show_who_sees_mark
  |> flashing ticks ~before |> changed

let after seconds t =
  let world = World.after (seconds *. ticks_in_a_second) t.world in
  goes_on t ~seconds ~world ~cues:(World.cues world) ~said:(World.said world)

let share t ~mine =
  let together =
    match t.together with
    | Some together -> { together with mine }
    | None -> { mine; orders = []; wants = None; awaits = None }
  in
  let is_his n = List.exists (Int.equal n) mine in
  let t = { t with led = Led.filter is_his t.led } in
  match together.awaits with
  | Some man when is_his man ->
      leading
        { t with together = Some { together with awaits = None } }
        (Led.singleton man)
  | Some _ | None -> { t with together = Some together }

let is_shared t = Option.is_some t.together

let asked t =
  match t.together with
  | None -> (t, [], None)
  | Some ({ orders; wants; awaits; mine = _ } as together) ->
      let awaits = if Option.is_some wants then wants else awaits in
      ( {
          t with
          together = Some { together with orders = []; wants = None; awaits };
        },
        List.rev orders,
        wants )

let start_world t = (again t).world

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

(* As much of its picture as shows of a gate that slides. *)
let sliding t (person : World.person) does slide =
  let opened =
    float_of_int person.worked
    /. float_of_int (Int.max 1 (Play.Device.takes does))
  in
  let piece = Play.Device.shown slide (Float.min 1. opened) in
  let whole number = Float.to_int (Float.round number) in
  Option.bind
    (Option.bind t.slides (fun pictures -> Wad.find pictures slide.picture))
    (fun picture ->
      Option.map
        (fun sprite ->
          {
            Scene.at = place person;
            sprite;
            dx = whole piece.dx;
            dy = whole piece.dy;
            mirrored = false;
            beneath = false;
          })
        (Formats.Sprite.part picture ~x:(whole piece.from_x)
           ~y:(whole piece.from_y) ~width:(whole piece.wide)
           ~height:(whole piece.high)))

(* What is drawn over it from somewhere else, and behind what hides it. *)
let over (at : Formats.Place.t) stands (figure : Scene.figure) =
  let from_x, from_y = Formats.Place.on_map at
  and to_x, to_y = Formats.Place.on_map stands in
  { figure with dx = figure.dx + to_x - from_x; dy = figure.dy + to_y - from_y }

let gun t (person : World.person) (turret : Mission.turret) angle =
  let at = place person in
  let turn = Walk.angle person.one.walk *. Float.pi /. 180. in
  let stands =
    {
      Formats.Place.x = at.x +. (turret.ahead *. cos turn);
      y = at.y +. (turret.ahead *. sin turn);
      z = at.z +. turret.above;
    }
  in
  Option.map (over at stands)
    (drawn t turret.looks ~at ~angle ~beneath:false (fun animation ->
         Option.map (fun one -> (one, 0)) (Animation.first animation)))

let figure t (person : World.person) =
  if person.indoors || person.covered then None
  else
    let beneath =
      match person.one.role with
      (* Whoever sits in it is drawn over it. *)
      | Vehicle { covered; _ } -> not covered
      | Device { does = Petrol _ | Bridge _; _ } -> true
      | Commando | Soldier _ -> not person.alive
      | Barrel | Station _ | House _ | Decoy | Thing _ | Dog _ | Device _
      | Wagon _ | Scenery ->
          false
    in
    let at, angle, slide =
      let at = place person in
      let ahead = Walk.angle person.one.walk in
      match person.one.role with
      (* What has no pictures for its gun turns as a whole. *)
      | Vehicle { turret = Some { looks = ""; _ }; _ } ->
          (at, Option.value person.gun ~default:ahead, None)
      | Device { does = Petrol { shown_at = x, y; _ }; slide; _ } ->
          ({ at with x = at.x +. x; y = at.y +. y }, ahead, slide)
      | Device { slide; _ } -> (at, ahead, slide)
      | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Wagon _ | Scenery ->
          (at, ahead, None)
    in
    match (person.one.role, slide) with
    | Device { does; _ }, Some slide -> sliding t person does slide
    | ( ( Device _ | Vehicle _ | Commando | Soldier _ | Barrel | Station _
        | House _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ),
        (Some _ | None) ) ->
        drawn t person.one.animation ~at ~angle ~beneath (fun animation ->
            Play.Pose.of_person animation person)

(* Those that turn with it are a boat's; an aeroplane's are where the map has
   them. *)
let fitting t (person : World.person) ~turns (one : Mission.fitting) =
  let at = place person and ahead = Walk.angle person.one.walk in
  let turn = if turns then ahead *. Float.pi /. 180. else 0. in
  let x = one.off.x and y = one.off.y in
  let stands =
    {
      Formats.Place.x = at.x +. (x *. cos turn) -. (y *. sin turn);
      y = at.y +. (x *. sin turn) +. (y *. cos turn);
      z = (if one.shadow then one.off.z else at.z +. one.off.z);
    }
  in
  Option.map (over at stands)
    (drawn t one.looks ~at ~angle:ahead ~beneath:false (fun animation ->
         Option.map
           (fun sequence ->
             (sequence, if person.alive then World.clock t.world else 0))
           (match one.pose with
           | Some pose -> Animation.find animation pose
           | None -> Animation.first animation)))

let fittings t (person : World.person) =
  match person.one.role with
  | Vehicle { drive = Submarine; fittings; _ } ->
      (* Those not fired yet. *)
      let left = List.fold_left (fun sum (_, n) -> sum + n) 0 person.counts in
      List.filteri (fun n _ -> n < left && person.alive) fittings
      |> List.filter_map (fitting t person ~turns:true)
  | Vehicle { fittings; _ } ->
      List.filter_map (fitting t person ~turns:false) fittings
  | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      []

let torpedo t (one : Play.State.torpedo) =
  drawn t "TORPEDO" ~at:one.at ~angle:one.angle ~beneath:false (fun animation ->
      Option.map (fun one -> (one, 0)) (Animation.first animation))

(* What is drawn of one, each over the last. *)
let figures t (person : World.person) =
  let its_gun =
    match (person.one.role, person.gun) with
    | Vehicle { turret = Some turret; _ }, Some angle
      when person.alive && not (String.equal turret.looks "") ->
        gun t person turret angle
    | ( ( Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _
        | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
        (Some _ | None) ) ->
        None
  in
  Option.to_list (figure t person) @ fittings t person @ Option.to_list its_gun

let burning t look (blast : World.blast) =
  drawn t look ~at:blast.at ~angle:0. ~beneath:false (fun animation ->
      Option.bind (Animation.first animation) (fun sequence ->
          let part = blast.since /. Animation.ticks sequence in
          if part < 1. then
            let frames = float_of_int (Animation.frames sequence) in
            Some (sequence, Float.to_int (part *. frames))
          else None))

let crater t at =
  drawn t crater_look ~at ~angle:0. ~beneath:true (fun animation ->
      Option.map (fun one -> (one, 0)) (Animation.find animation "GRANDE"))

(* Whose face is at that place in the panel. *)
let of_face t number =
  Option.bind (List.nth_opt t.mission.knapsacks number) (fun (man, _) ->
      List.find_map
        (fun (person : World.person) ->
          if String.equal man person.one.name then Some person.number else None)
        (ours t))

(* By who he is, as the original's keys are. *)
let men_of_key = function
  | 1 -> [ "COMANDO" ]
  | 2 -> [ "FRANCOT" ]
  | 3 -> [ "LANCHERO" ]
  | 4 -> [ "ARTIFIC"; "INGENIERO" ]
  | 5 -> [ "CONDUC" ]
  | 6 -> [ "ESPIA" ]
  | 7 -> [ "PILOTO"; "PRESO" ]
  | _ -> []

let lead t key =
  let names = men_of_key key in
  let his (person : World.person) =
    List.exists (String.equal person.one.name) names
  in
  if key = 0 then { t with led = Led.empty }
  else
    Option.fold
      (List.find_opt his (ours t))
      ~none:t
      ~some:(fun (person : World.person) ->
        leading t (Led.singleton person.number))

(* Alone, or nobody where he was led; [too], besides the others. *)
let choose t ~too n =
  leading t
    (if Led.mem n t.led then if too then Led.remove n t.led else Led.empty
     else if too then Led.add n t.led
     else Led.singleton n)

let give t orders =
  match t.together with
  | None -> { t with world = List.fold_left Command.carry_out t.world orders }
  | Some together ->
      let orders = List.rev_append orders together.orders in
      { t with together = Some { together with orders } }

(* Each of those who are led is told the same. *)
let order deed t =
  give t
    (List.map
       (fun (person : World.person) ->
         Command.Does { who = person.number; deed })
       (led t))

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
            alive = person.alive;
            led = person.alive && Led.mem person.number t.led;
            flashes = flashes t person.number;
            turned =
              Option.value (Turned.find_opt person.number t.turned) ~default:0.;
            things = person.things;
            counts = person.counts;
          }
      else None)
    (World.people t.world)

(* The mission keeps some soldiers beside the map until they are wanted. *)
let on_map t places =
  List.filter
    (fun (x, y) -> x >= 0 && y >= 0 && x < width t && y < height t)
    (List.map Formats.Place.on_map places)

(* What is to be blown up, while it stands. *)
let goals t =
  let people = World.people t.world in
  List.filter_map
    (fun name ->
      Option.map place
        (List.find_opt
           (fun (person : World.person) ->
             String.equal (String.uppercase_ascii person.one.name) name)
           people))
    t.mission.objectives

let soldiers t =
  List.filter
    (fun (person : World.person) ->
      person.alive
      &&
      match person.one.role with
      | Soldier _ -> true
      | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          false)
    (World.people t.world)

let panel t ~notebook ~seen ~width ~height ~side =
  let hand =
    match (t.reach, tool t) with
    | Some Look, _ -> Some Desk.Looking
    | Some Film, _ -> Some Filming
    | Some Ask, _ -> Some Asking
    | None, tool -> Option.map (fun kind -> Desk.Tool kind) tool
  in
  let notebook =
    {
      Desk.shown = notebook;
      ours = on_map t (List.map place (ours t));
      theirs = on_map t (List.map place (soldiers t));
      goals = on_map t (goals t);
      seen;
    }
  in
  Desk.panel t.desk t.mission ~men:(men t) ~hand ~notebook ~width ~height ~side

let put_away t = order (Take None) t

let take_item t kind =
  if Option.equal String.equal (tool t) (Some kind) then put_away t
  else order (Take (Some kind)) t

let items t = Desk.items t.desk t.mission ~men:(men t)

let take t kinds =
  let items = items t in
  let there kind = List.exists (String.equal kind) items in
  Option.fold (List.find_opt there kinds) ~none:t ~some:(take_item t)

let lie_down t = order Lie_down t
let stand_up t = order Stand_up t
let reaching t = Option.is_some t.reach
let give_up t = { t with reach = None }
let show_no_view t = { t with shown = None; mark = None }

let reach_for t reach =
  let same =
    match (t.reach, reach) with
    | Some Look, Look | Some Film, Film | Some Ask, Ask -> true
    | (Some (Look | Film | Ask) | None), (Look | Film | Ask) -> false
  in
  { t with reach = (if same then None else Some reach) }

let click_panel t ~too = function
  | Picture.Panel.Face number ->
      Option.fold (of_face t number) ~none:t ~some:(choose t ~too)
  | Item number ->
      Option.fold (List.nth_opt (items t) number) ~none:t ~some:(take_item t)
  | Lie_down -> lie_down t
  | Stand_up -> stand_up t
  | Eye -> reach_for t Look
  | Camera -> reach_for t Film
  | Help -> reach_for t Ask
  | Corner | Page _ | Bare -> t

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
  leading t (Led.of_list (List.map number (List.filter within (ours t))))

(* What has no picture of its own, or too small a one, has a place for a click
   on it: its script's, or about as big as a man, or all the ladder. *)
let place_to_click t (person : World.person) =
  let at_x, at_y = Formats.Place.on_map (place person) in
  let round (left, top, width, height) =
    (at_x + left, at_y + top, at_x + left + width, at_y + top + height)
  in
  match (person.one.role, person.one.picked) with
  | Device { does = Ladder { bottom; top; hangs = _ }; _ }, _ ->
      let bottom_x, bottom_y = Formats.Place.on_map bottom in
      let top_x, top_y = Formats.Place.on_map top in
      Some
        ( Int.min bottom_x top_x - 14,
          top_y - 10,
          Int.max bottom_x top_x + 14,
          bottom_y + 8 )
  | Device _, Some box -> Some (round box)
  | Device { slide = Some _; _ }, None -> edges t person
  | Device _, None -> (
      match edges t person with
      | Some edges -> Some edges
      | None -> Some (round (-15, -40, 30, 50)))
  | ( ( Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
      | Thing _ | Dog _ | Wagon _ | Scenery ),
      (Some _ | None) ) ->
      edges t person

let under t people ~x ~y =
  let holds person =
    match place_to_click t person with
    | Some (left, top, right, bottom) ->
        left <= x && x < right && top <= y && y < bottom
    | None -> false
  in
  let nearest_first a b = Float.compare (place b).y (place a).y in
  List.sort nearest_first (List.filter holds people)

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
  match (under t (guards t) ~x ~y, t.shown) with
  | person :: _, Some shown when person.number = shown ->
      { t with shown = None }
  | person :: _, (Some _ | None) -> { t with shown = Some person.number }
  | [], (Some _ | None) ->
      let mark =
        match Ground.shown_at (World.ground t.world) ~x ~y with
        | at :: _ -> Some (at, false)
        | [] -> None
      in
      { t with shown = None; mark }

(* The house whose door is there, and whether one can hide in it. *)
let house_at t ~x ~y =
  List.find_map
    (fun (person : World.person) ->
      match person.one.role with
      | House { hides; box = left, top, width, height; _ } ->
          let at_x, at_y = Formats.Place.on_map (place person) in
          let across = x - at_x - left and down = y - at_y - top in
          if across >= 0 && across < width && down >= 0 && down < height then
            Some (person.number, hides)
          else None
      | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          None)
    (World.people t.world)

type aim =
  | Man of int  (** of the player's, to be led *)
  | Target of { number : int; reached : bool }
      (** for what is in hand; a gun may not reach it *)
  | Throw_to of { at : Formats.Place.t; reached : bool }
  | Take_from of int
  | Vehicle_at of int
  | House_at of int
  | Works_at of int  (** a switch, a gate, a ladder *)
  | Walls_at of Ground.wall list  (** for one who climbs *)
  | Fire_at of Formats.Place.t  (** with the gun of what he is in *)
  | Ground_there
  | Nothing

(* What each thing is used on. *)
let is_for kind (person : World.person) =
  match (kind, person.one.role) with
  | "IT_CUCHILLO", Soldier _ -> person.alive
  | "IT_MANO", Soldier _ -> not person.alive
  | "IT_MANO", (Barrel | Decoy) -> true
  | "IT_MANO", Vehicle { drive = Rowed; explodes = None; _ } -> true
  | "IT_MANO", Thing (Bomb _ | Trap) -> true
  | "IT_JERINGUILLALETAL", Soldier _ -> person.alive
  | "IT_INSIGNIA", Soldier { weapon = Rifle | Pistol | Machine_gun; _ } ->
      person.alive
  | "IT_BOTIQUIN", Commando -> person.alive && person.health < 1.
  | ( ("IT_PISTOLA" | "IT_METRALLETA" | "IT_ARPON" | "IT_MIRILLA"),
      (Soldier _ | Barrel) ) ->
      person.alive
  | ( _,
      ( Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ) ) ->
      false

let is_gun = function
  | "IT_PISTOLA" | "IT_METRALLETA" | "IT_ARPON" | "IT_MIRILLA" -> true
  | _ -> false

let aim t ~too ~x ~y =
  let people = World.people t.world in
  let first keep =
    match under t (List.filter keep people) ~x ~y with
    | person :: _ -> Some person.number
    | [] -> None
  in
  let chosen = tool t and men = led t in
  (* At one's feet, or on the ground. *)
  let spot () =
    match under t people ~x ~y with
    | person :: _ -> Some (place person)
    | [] -> (
        match Ground.shown_at (World.ground t.world) ~x ~y with
        | at :: _ -> Some at
        | [] -> Ground.water_at (World.ground t.world) ~x ~y)
  in
  let throw () =
    Option.map
      (fun at ->
        let gets_there (man : World.person) =
          match World.throws t.world man.number ~at with
          | Some `Yes -> true
          | Some `No | None -> false
        in
        Throw_to { at; reached = List.exists gets_there men })
      (spot ())
  in
  let from () =
    Option.map
      (fun number -> Take_from number)
      (first (fun person ->
           List.exists
             (fun (man : World.person) ->
               World.offers t.world man.number ~from:person.number)
             men))
  in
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
  (* Whoever sits in a vehicle is in the way of a click on it. *)
  let boarding =
    List.exists (fun (person : World.person) -> not person.aboard) men
  in
  let man () =
    Option.map
      (fun number -> Man number)
      (first (fun person ->
           is_ours person && person.alive && not (boarding && person.aboard)))
  in
  let vehicle () =
    if List.is_empty men then None
    else
      Option.map
        (fun number -> Vehicle_at number)
        (first (fun person ->
             match person.one.role with
             | Vehicle _ -> person.alive
             | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
             | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
                 false))
  in
  (* Whoever is in one already is to come out, wherever the click is. *)
  let house () =
    if
      List.is_empty men
      || List.exists (fun (person : World.person) -> person.indoors) men
    then None
    else
      Option.bind (house_at t ~x ~y) (fun (number, hides) ->
          if hides then Some (House_at number) else None)
  in
  let works () =
    let one_can (target : World.person) =
      List.exists
        (fun (man : World.person) ->
          World.can_work t.world man.number ~on:target.number)
        men
    in
    Option.map (fun number -> Works_at number) (first one_can)
  in
  let walls () =
    match chosen with
    | Some kind when not (String.equal kind "IT_PIOLET") -> None
    | Some _ | None -> (
        let climbs (man : World.person) = World.can_climb t.world man.number in
        if not (List.exists climbs men) then None
        else
          match Ground.walls_at (World.ground t.world) ~x ~y with
          | [] -> None
          | walls -> Some (Walls_at walls))
  in
  (* What can go somewhere shoots only when it is told to. *)
  let shoots =
    List.exists
      (fun (man : World.person) ->
        match World.has_gun t.world man.number with
        | Some `Stands -> true
        | Some `Goes -> too
        | None -> false)
      men
  in
  let found =
    match chosen with
    | Some "IT_GRANADA" -> throw ()
    | (Some _ | None) when shoots -> (
        match man () with
        | Some man when not too -> Some man
        | Some _ | None -> Option.map (fun at -> Fire_at at) (spot ()))
    | Some _ | None ->
        target |> otherwise man |> otherwise from |> otherwise works
        |> otherwise vehicle |> otherwise house |> otherwise walls
  in
  match found with
  | Some aim -> aim
  | None ->
      if List.is_empty men || Option.fold chosen ~none:false ~some:is_gun then
        Nothing
      else Ground_there

(* {2 Whom the view goes with} *)

let follow t ~x ~y =
  match under t (World.people t.world) ~x ~y with
  | person :: _ -> { t with followed = Some person.number }
  | [] -> { t with followed = None }

let stop_following t = { t with followed = None }
let follows t = t.followed

let led_alone t =
  match led t with
  | [ man ] -> Some (Formats.Place.on_map (place man))
  | [] | _ :: _ :: _ -> None

let following t followed = { t with followed }

let followed t =
  Option.bind t.followed (fun number ->
      Option.map
        (fun person -> Formats.Place.on_map (place person))
        (List.find_opt
           (fun (person : World.person) -> person.number = number)
           (World.people t.world)))

(* {2 A click} *)

let act t ~x ~y ~double ~too =
  match aim t ~too ~x ~y with
  (* The first click of a double one has chosen him already. *)
  | Man (_ : int) when double -> t
  | Man number -> choose t ~too number
  | Target { number; reached = _ } ->
      order (Use { on = number; run = double }) t
  | Throw_to { at; reached = _ } -> order (Throw at) t
  | Take_from from -> order (Collect { from; run = double }) t
  | Vehicle_at vehicle -> order (Embark { vehicle; run = double }) t
  | House_at house -> order (Enter { house; run = double }) t
  | Works_at on -> order (Work { on; run = double }) t
  | Walls_at walls -> order (Climb { walls; run = double }) t
  | Fire_at at -> order (Fire at) t
  | Nothing -> t
  | Ground_there ->
      let ground = World.ground t.world in
      let who = List.map (fun (p : World.person) -> p.number) (led t) in
      give t
        [
          Go
            {
              who;
              run = double;
              water = Ground.water_at ground ~x ~y;
              places = Ground.shown_at ground ~x ~y;
            };
        ]

(* The eye and the camera stay in hand until they are on someone. *)
let click t ~x ~y ~double ~too =
  let on people = not (List.is_empty (under t people ~x ~y)) in
  match t.reach with
  | None -> act t ~x ~y ~double ~too
  | Some Look -> { (show_view t ~x ~y) with reach = None }
  | Some Film ->
      if on (World.people t.world) then { (follow t ~x ~y) with reach = None }
      else t
  | Some Ask -> { t with reach = None }

(* {2 What it is called} *)

let name_of t (person : World.person) =
  let key =
    match (person.one.role, person.one.name) with
    | Commando, "COMANDO" -> Some "0COM"
    | Commando, "FRANCOT" -> Some "0FRA"
    | Commando, "LANCHERO" -> Some "0LAN"
    | Commando, ("ARTIFIC" | "INGENIERO") -> Some "0ART"
    | Commando, "CONDUC" -> Some "0CON"
    | Commando, "ESPIA" -> Some "0ESP"
    | Commando, "PILOTO" -> Some "0PIL"
    | Commando, "PRESO" -> Some "0PRE"
    | Commando, _ -> None
    | Soldier { weapon = Nest | Bunker _; _ }, _ -> Some "0AMA"
    | Soldier { weapon = Rifle | Pistol | Machine_gun | Turret | Nothing; _ }, _
      ->
        Some "0SOL"
    | Barrel, _ -> Some "0BAR"
    | Vehicle { called; _ }, _ -> Some called
    | Decoy, _ -> Some "0SEN"
    | Thing (Bomb _), _ -> Some "0BOM"
    | Thing Trap, _ -> Some "0CEP"
    | Thing Uniform, _ -> Some "0UNI"
    | Thing (Box content), _ -> (
        match (person.move, content) with
        | Some _, _ -> Some "EMPT"
        | None, Bombs -> Some "RBMB"
        | None, Rounds { weapon = "IT_METRALLETA"; _ } -> Some "MGN0"
        | None, Rounds { weapon = "IT_GRANADA"; _ } -> Some "GRN0"
        | None, Rounds _ -> Some "BULL")
    | (Scenery | Station _ | House _ | Dog _ | Device _ | Wagon _), _ ->
        person.one.tip
  in
  Option.bind key (Desk.text t.desk)

let men_to_lead t =
  List.filter_map
    (fun (person : World.person) ->
      let name = person.one.name in
      if person.one.captive then None
      else Some (person.number, Option.value (name_of t person) ~default:name))
    (ours t)

let name_at t ~x ~y =
  match List.find_map (name_of t) (under t (World.people t.world) ~x ~y) with
  | Some name -> Some name
  | None -> (
      match (Desk.place_name t.desk ~x ~y, house_at t ~x ~y) with
      | Some name, _ -> Some name
      | None, Some _ -> Desk.text t.desk "0CAS"
      | None, None -> None)

let name_on_panel t = function
  | Picture.Panel.Face number ->
      Option.bind (of_face t number) (fun number ->
          Option.bind
            (List.find_opt
               (fun (person : World.person) -> person.number = number)
               (ours t))
            (name_of t))
  | Item number ->
      Option.bind
        (List.nth_opt (items t) number)
        (fun kind ->
          let count =
            List.find_map
              (fun (person : World.person) -> List.assoc_opt kind person.counts)
              (led t)
          in
          Desk.item_name t.desk kind ~count)
  | Lie_down -> Desk.text t.desk "AGAC"
  | Stand_up -> Desk.text t.desk "LEVA"
  | Corner -> Desk.text t.desk "SBRI"
  | Eye | Camera | Help | Page _ | Bare -> None

let asking t =
  match t.reach with Some Ask -> true | Some (Look | Film) | None -> false

let desk t = t.desk

(* {2 The pointer} *)

let named t ~middle name =
  Option.map
    (fun sprite ->
      let half side = if middle then side / 2 else 0 in
      ( sprite,
        half (Formats.Sprite.width sprite),
        half (Formats.Sprite.height sprite) ))
    (Desk.pointer t.desk name)

let arrow t = named t ~middle:false "C_FLECHA.RLE"

(* It blinks over a guard; how fast is a guess. *)
let eye t ~x ~y =
  let shut =
    Float.rem t.clock 10. < 3. && not (List.is_empty (under t (guards t) ~x ~y))
  in
  named t ~middle:true (if shut then "C_OJO1.RLE" else "C_OJO2.RLE")

(* The sight is green, and red on what it would hit. *)
let aiming t ~x ~y =
  let aimed = aim t ~too:false ~x ~y in
  let picture =
    match (tool t, aimed) with
    | (Some _ | None), Man _ | None, _ -> None
    | Some kind, Target { reached = true; _ } when is_gun kind ->
        Some "C_MIRA2.RLE"
    | Some kind, Target { reached = false; _ } when is_gun kind ->
        Some "C_NMIRA2.RLE"
    | ( Some kind,
        ( Nothing | Take_from _ | Vehicle_at _ | House_at _ | Works_at _
        | Walls_at _ | Fire_at _ | Ground_there | Target _ | Throw_to _ ) )
      when is_gun kind ->
        Some "C_MIRA1.RLE"
    | Some "IT_CUCHILLO", Target _ -> Some "C_FACA.RLE"
    | ( Some "IT_CUCHILLO",
        ( Nothing | Take_from _ | Vehicle_at _ | House_at _ | Works_at _
        | Walls_at _ | Fire_at _ | Ground_there | Throw_to _ ) ) ->
        Some "C_NFACA.RLE"
    | Some "IT_BOTIQUIN", _ -> Some "C_MEDIC.RLE"
    | Some "IT_GRANADA", Throw_to { reached = true; _ } -> Some "C_GRANA.RLE"
    | Some "IT_GRANADA", _ -> Some "C_NGRANA.RLE"
    | Some "IT_JERINGUILLALETAL", Target _ -> Some "C_CHUTA.RLE"
    | Some "IT_JERINGUILLALETAL", _ -> Some "C_NCHUTA.RLE"
    | Some "IT_INSIGNIA", Target _ ->
        Some
          (if Float.rem t.clock 10. < 5. then "C_GORRA1.RLE" else "C_GORRA2.RLE")
    | Some "IT_INSIGNIA", _ -> Some "C_GORRA1.RLE"
    | Some "IT_ALICATE", Works_at _ ->
        Some
          (if Float.rem t.clock 10. < 5. then "C_GONZO1.RLE" else "C_GONZO2.RLE")
    | Some "IT_ALICATE", _ -> Some "C_NGONZO.RLE"
    | Some "IT_MANO", Target _ -> Some "C_MANO1.RLE"
    | ( Some "IT_MANO",
        ( Nothing | Take_from _ | Vehicle_at _ | House_at _ | Works_at _
        | Walls_at _ | Fire_at _ | Ground_there | Throw_to _ ) ) ->
        Some "C_NMANO.RLE"
    | ( Some _,
        ( Nothing | Take_from _ | Vehicle_at _ | House_at _ | Works_at _
        | Walls_at _ | Fire_at _ | Ground_there | Target _ | Throw_to _ ) ) ->
        None
  in
  match Option.bind picture (named t ~middle:true) with
  | Some pointer -> Some pointer
  | None -> (
      let aboard =
        List.exists (fun (person : World.person) -> person.aboard) (led t)
      in
      match aimed with
      | Fire_at _ -> named t ~middle:true "C_MIRA1.RLE"
      | Walls_at _ -> named t ~middle:true "C_PICO.RLE"
      | Take_from _ | Vehicle_at _ | House_at _ | Works_at _ ->
          named t ~middle:true "C_USAR1.RLE"
      (* He keeps the axe out until he is off the wall, wherever the mouse is. *)
      | Ground_there
        when List.exists
               (fun (man : World.person) -> World.on_wall t.world man.number)
               (led t) ->
          named t ~middle:true "C_PICO.RLE"
      | Ground_there ->
          named t ~middle:false
            (if aboard then "C_AGUA.RLE" else "C_TIERRA.RLE")
      | Man _ | Target _ | Throw_to _ | Nothing -> arrow t)

let pointer t ~x ~y =
  match t.reach with
  | Some Look -> eye t ~x ~y
  | Some Film -> named t ~middle:true "C_CAM1.RLE"
  | Some Ask -> named t ~middle:false "C_INTROG.RLE"
  | None -> aiming t ~x ~y

(* {1 What the guards see} *)

(* RGB565: green near and far, or orange where green would not show. *)
let view_colour ~pale ~near =
  match (pale, near) with
  | false, true -> 0x05ed
  | false, false -> 0x032b
  | true, true -> 0xd360
  | true, false -> 0x6a60

let view t =
  let patches (one : Mission.one) watch =
    List.map
      (fun ({ outline; near } : Watch.patch) ->
        { Scene.outline; colour = view_colour ~pale:t.mission.pale ~near })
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

(* A cross two pixels thick. The original's is red too; its shape is a guess. *)
let draw_mark canvas x y =
  for by = -6 to 6 do
    List.iter
      (fun beside ->
        Canvas.set canvas ~x:(x + by + beside) ~y:(y + by) 0xf800;
        Canvas.set canvas ~x:(x + by + beside) ~y:(y - by) 0xf800)
      [ 0; 1 ]
  done

(* Here and there along them, each for a moment. How they look is a guess. *)
let draw_sparks t canvas ~x ~y =
  let moment = Float.to_int (t.clock /. 3.) in
  let spark (volume : Volumes.volume) n =
    let random = Hashtbl.hash (volume.name, moment, n) in
    match volume.outline with
    | Corners ((x0, y0) :: _ :: (x1, y1) :: _) when random land 3 = 0 ->
        let part = float_of_int ((random lsr 2) land 1023) /. 1023. in
        let between a b = float_of_int a +. (part *. float_of_int (b - a)) in
        let at =
          {
            Formats.Place.x = float_of_int volume.x +. between x0 x1;
            y = float_of_int volume.y +. between y0 y1;
            z =
              float_of_int
                (volume.bottom + ((random lsr 12) mod Int.max 1 volume.height));
          }
        in
        let across, down = Formats.Place.on_map at in
        let dot dx dy colour =
          Canvas.set canvas ~x:(across - x + dx) ~y:(down - y + dy) colour
        in
        List.iter
          (fun (dx, dy) ->
            dot dx dy 0xffff;
            dot (2 * dx) (2 * dy) 0x9eff)
          [ (0, 0); (1, 0); (-1, 0); (0, 1); (0, -1); (1, 1); (-1, -1) ]
    | Corners _ | Round _ -> ()
  in
  let volumes = Scene.volumes t.scene in
  List.iter
    (fun name ->
      List.iter
        (fun (volume : Volumes.volume) ->
          if String.equal (String.uppercase_ascii volume.name) name then
            for n = 1 to Int.max 1 (List.length volume.tiles / 3) do
              spark volume n
            done)
        volumes.volumes)
    (World.sparks t.world)

let draw t canvas ~x ~y =
  Scene.draw t.scene canvas ~x ~y ~patches:(view t)
    ~rings:
      (List.map place
         (List.filter
            (fun (person : World.person) -> not person.indoors)
            (led t)))
    ~prints:
      (List.map
         (fun { World.foot; way; age } -> { Scene.foot; way; age })
         (World.prints t.world))
    (List.filter_map (crater t) (World.craters t.world)
    @ List.concat_map (figures t) (World.people t.world)
    @ List.filter_map (torpedo t) (World.torpedoes t.world)
    @ List.filter_map (burning t flame_look) (World.flames t.world)
    @ List.filter_map (burning t blast_look) (World.blasts t.world));
  draw_sparks t canvas ~x ~y;
  Option.iter
    (fun (at, _) ->
      let across, down = Formats.Place.on_map at in
      draw_mark canvas (across - x) (down - y))
    t.mark
