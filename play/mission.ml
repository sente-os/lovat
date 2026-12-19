module Place = Formats.Place
module Script = Formats.Script

type gait = Walking | Running | Crawling
type weapon = Rifle | Pistol | Machine_gun | Nest
type seat = { ahead : float; aside : float; out : float }

type outline =
  | Round of float
  | Box of { ahead : float; behind : float; aside : float }

type drive = Rowed | Driven of { reverses : float }
type blast = By_bomb | By_little | By_shell | By_vehicle | By_house

type vehicle = {
  drive : drive;
  speed : float;
  fast : float;
  outline : outline;
  covered : bool;
  crushes : int option;
  explodes : explosion option;
  seats : seat list;
  called : string;
}

and explosion = {
  shots : int option;
  falls_to : blast list;
  burning : int;
  reach : float;
  harm : int;
}

type content = Rounds of { weapon : string; count : int } | Bombs
type thing = Bomb of { fuse : int option } | Trap | Uniform | Box of content

type role =
  | Commando
  | Soldier of {
      temper : Mind.temper;
      leaves : bool;
      weapon : weapon;
      patrol : string option;
    }
  | Barrel
  | Station of {
      radius : float;
      damage : int;
      lasts : int;
      ruin : Formats.Volumes.swap list;
      falls_to : blast list;
    }
  | Vehicle of vehicle
  | House of {
      hides : bool;
      building : string option;
      box : int * int * int * int;
    }
  | Decoy
  | Thing of thing
  | Scenery

type disguise = { look : string; begins : bool }

type one = {
  name : string;
  animation : string;
  role : role;
  gait : gait;
  run : float;
  walk : Walk.t;
  watch : Watch.t option;
  holds : one list;
  rounds : (string * int) list;
  disguise : disguise option;
}

let ours one =
  match one.role with
  | Commando -> true
  | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Scenery ->
      false

type item = { kind : string; at_hand : bool }
type notebook = { picture : string; scale : float; x : float; y : float }

type t = {
  ones : one list;
  objectives : string list;
  knapsacks : (string * item list) list;
  notebook : notebook option;
  briefing : string option;
  tips : string option;
  volumes : string option;
  sectors : string option;
  pictures : string option;
  intro : string option;
  start : (int * int) option;
}

let empty =
  {
    ones = [];
    objectives = [];
    knapsacks = [];
    notebook = None;
    briefing = None;
    tips = None;
    volumes = None;
    sectors = None;
    pictures = None;
    intro = None;
    start = None;
  }

type error =
  | Bad_script of { file : string; error : Script.error }
  | Not_a_mission
  | No_macro of string

let error_to_string = function
  | Bad_script { file; error } -> file ^ ": " ^ Script.error_to_string error
  | Not_a_mission -> "the mission's script holds no mission"
  | No_macro name -> Printf.sprintf "the mission's macro %s is missing" name

let ( let* ) = Result.bind

(* For a route that gives none. *)
let usual_speed = 1.5

(* One behind another. In the original a patrol's places are 40 one way and 30
   the other: a guess, that 40 is the way they march. *)
let patrol_spacing = 40.

let name items =
  String.uppercase_ascii (Option.value (Script.word items "TOKEN") ~default:"")

let stop = function
  | Script.Word _ -> None
  | List items ->
      Option.map
        (fun at ->
          {
            Walk.at;
            wait = Option.value (Script.number items "ESPERA") ~default:0.;
            angle = Script.number items "ANGULO";
          })
        (Script.place items "XYZ")

let walk route ~from ~angle =
  let stops =
    List.filter_map stop (Option.value (Script.list route "RUTA") ~default:[])
  in
  let ending =
    match Option.map String.uppercase_ascii (Script.word route "TIPORUTA") with
    | Some "LOOP" -> Walk.Round
    | Some "PINGPONG" -> Back
    (* For now EXIT and JUMP stop too, which leave the map. *)
    | Some ("STOPPED" | "EXIT" | "JUMP") -> Stay
    | Some _ | None -> Round
  in
  let speed = Option.value (Script.number route "VEL") ~default:usual_speed in
  Walk.along stops ending ~speed ~from ~angle

let first_route items name =
  match Script.anywhere items name with
  | Some (List (List route :: _)) -> Some route
  | Some (List _ | Word _) | None -> None

let angle items = Option.value (Script.number items "ANGULO") ~default:0.

(* Of the player's men, by the names the original's scripts give them. *)
let run_of items = match name items with "COMANDO" | "CONDUC" -> 6. | _ -> 5.

(* The fields of what one can do, as [AcVigilar], wherever it is listed. *)
let rec action items wanted =
  let is_it name = String.equal (String.uppercase_ascii name) wanted in
  match items with
  | Script.Word name :: Script.List fields :: _ when is_it name -> Some fields
  | Script.List inner :: rest -> (
      match action inner wanted with
      | Some fields -> Some fields
      | None -> action rest wanted)
  | Word _ :: rest -> action rest wanted
  | [] -> None

(* Those whose script names none shoot rifles. *)
let weapon name =
  match Option.map String.uppercase_ascii name with
  | Some "METRALLETA" -> Machine_gun
  | Some "PISTOLA" -> Pistol
  | Some _ | None -> Rifle

(* How nervous one must be to shoot, where the script says nothing. *)
let usual_threshold = 50.

let lists items name =
  List.filter_map
    (function Script.List items -> Some items | Word _ -> None)
    (Option.value (Script.list items name) ~default:[])

(* Pictures by turns: what was, and what is, [NADA] for nothing. *)
let rec pairs = function
  | Script.Word old :: Script.Word now :: rest ->
      let now =
        if String.equal (String.uppercase_ascii now) "NADA" then None
        else Some now
      in
      (old, now) :: pairs rest
  | _ :: _ | [] -> []

(* What blows it up, at the first. In the original each has a count, which is
   always 1, or less for never. *)
let falls_to fields =
  match Script.list fields "IMPACTOS" with
  | None -> [ By_bomb; By_little; By_shell; By_vehicle; By_house ]
  | Some hits ->
      List.filter_map
        (fun (name, blast) ->
          match Script.number hits name with
          | Some count when count > 0. -> Some blast
          | Some _ | None -> None)
        [
          ("BOMBA", By_bomb);
          ("EXPLOSIONMENOR", By_little);
          ("GRANADA", By_little);
          ("PEPINAZOTANQUE", By_shell);
          ("EXPLOTAVEH", By_vehicle);
          ("EXPLOTACASA", By_house);
        ]

let station fields =
  let number name usual =
    Option.value (Script.number fields name) ~default:usual
  in
  let swap fields =
    Option.map
      (fun volume ->
        {
          Formats.Volumes.volume;
          pictures =
            pairs (Option.value (Script.list fields "TILES") ~default:[]);
        })
      (Script.word fields "MAPA")
  in
  Station
    {
      radius = number "RADIO" 100.;
      damage = Float.to_int (number "DANO" 0.);
      lasts = Float.to_int (number "TIEMPO" 48.);
      ruin = List.filter_map swap (lists fields "CAMBIATILES");
      falls_to = falls_to fields;
    }

(* Its outline is a ring, or corners round its middle. *)
let outline items =
  let ring =
    match Script.anywhere items "R" with
    | Some (Word word) -> float_of_string_opt word
    | Some (List _) | None -> None
  in
  let corners =
    match Script.anywhere items "VERT" with
    | Some (List corners) ->
        List.filter_map
          (function
            | Script.List [ Word x; Word y ] -> (
                match (float_of_string_opt x, float_of_string_opt y) with
                | Some x, Some y -> Some (x, y)
                | Some _, None | None, (Some _ | None) -> None)
            | List _ | Word _ -> None)
          corners
    | Some (Word _) | None -> []
  in
  let most of_corner =
    List.fold_left
      (fun far corner -> Float.max far (of_corner corner))
      0. corners
  in
  match corners with
  | [] -> Round (Option.value ring ~default:30.)
  | _ :: _ ->
      Box
        {
          ahead = most fst;
          behind = most (fun (x, _) -> -.x);
          aside = most (fun (_, y) -> Float.abs y);
        }

let vehicle items =
  let seat fields =
    Option.map
      (fun (at : Place.t) ->
        {
          ahead = at.x;
          aside = at.y;
          out = Option.value (Script.number fields "ANGULOSALIDA") ~default:0.;
        })
      (Script.place fields "ENTRADA")
  in
  let anywhere name =
    match Script.anywhere items name with
    | Some (Word word) -> float_of_string_opt word
    | Some (List _) | None -> None
  in
  let explosion fields =
    let number name ~usual =
      Option.value (Script.number fields name) ~default:usual
    in
    let shots =
      Option.bind (Script.list fields "IMPACTOS") (fun hits ->
          Script.number hits "DISPARO")
    in
    {
      shots =
        (match shots with
        | Some shots when shots > 0. -> Some (Float.to_int shots)
        | Some _ -> None
        | None -> Some 30);
      falls_to = falls_to fields;
      burning = Float.to_int (number "TIEMPO" ~usual:48.);
      reach = number "RADIO" ~usual:100.;
      harm = Float.to_int (number "DANO" ~usual:0.);
    }
  in
  let of_drive fields drive =
    let number name ~usual =
      Option.value (Script.number fields name) ~default:usual
    in
    let outline =
      outline (Option.value (Script.list items "VOLCOLISION") ~default:[])
    in
    Vehicle
      {
        drive;
        speed = number "NORMALVEL" ~usual:5.;
        fast = number "FASTVEL" ~usual:10.;
        outline;
        covered = Option.is_none (action items "ACVEHDESCUBIERTO");
        crushes =
          (if number "ATROPELLA" ~usual:1. > 0. then
             Some (Float.to_int (number "FUERZA" ~usual:0.))
           else None);
        explodes = Option.map explosion (action items "ACEXPLOTAVEH");
        seats = List.filter_map seat (lists fields "INFO");
        called = Option.value (Script.word items "TIP") ~default:"";
      }
  in
  Option.bind (action items "ACPILOTAJE") (fun fields ->
      match
        Option.map String.uppercase_ascii (Script.word fields "TIPOVEH")
      with
      | Some "BALSA" -> Some (of_drive fields Rowed)
      | Some "TIERRA" ->
          let reverses = Option.value (anywhere "ANGREV") ~default:110. in
          Some (of_drive fields (Driven { reverses }))
      | Some _ | None -> None)

let house items fields =
  let number name = Option.value (Script.number fields name) ~default:0. in
  let box =
    List.filter_map
      (function Script.Word word -> int_of_string_opt word | List _ -> None)
      (Option.value (Script.list items "BOXSELECCIONREL") ~default:[])
  in
  House
    {
      hides = number "CARCEL" <= 0. && number "NUMREGENSOLDIERS" <= 0.;
      building =
        Option.map String.uppercase_ascii
          (Option.bind (action items "ACCASALOGICA") (fun fields ->
               Script.word fields "TOKENCASA"));
      box =
        (match box with
        | [ left; top; width; height ] -> (left, top, width, height)
        | _ -> (-15, -55, 31, 50));
    }

let weapons =
  [
    ("PISTOLA", "IT_PISTOLA");
    ("MIRILLA", "IT_MIRILLA");
    ("METRALLETA", "IT_METRALLETA");
    ("GRANADA", "IT_GRANADA");
    ("ARPON", "IT_ARPON");
  ]

(* What lies about, to be taken or trodden on. *)
let lying items =
  let box fields ~count =
    Option.map
      (fun weapon ->
        let count = Option.value (Script.number fields count) ~default:0. in
        Box (Rounds { weapon; count = Float.to_int count }))
      (Option.bind (Script.word fields "TOKENARMA") (fun arm ->
           List.assoc_opt (String.uppercase_ascii arm) weapons))
  in
  let kinds =
    [
      ( "ACBOMBA",
        fun fields ->
          let fuse =
            Option.value (Script.number fields "RETARDO") ~default:150.
          in
          Some
            (Bomb
               { fuse = (if fuse > 0. then Some (Float.to_int fuse) else None) })
      );
      ("ACCEPO", fun _ -> Some Trap);
      ("ACUNIFORME", fun _ -> Some Uniform);
      ("ACRECARGA", box ~count:"BALASRECARGA");
      ("ACRECOGEARMA", box ~count:"BALASINICIALES");
      ("ACCOGEBOMBAS", fun _ -> Some (Box Bombs));
    ]
  in
  List.find_map (fun (name, kind) -> Option.bind (action items name) kind) kinds

(* How often each of his weapons can shoot. *)
let rounds items =
  match action items "AUDISPARAR" with
  | None -> []
  | Some fields ->
      List.filter_map
        (fun (name, weapon) ->
          Option.map
            (fun count -> (weapon, Float.to_int count))
            (Script.number fields name))
        [
          ("MUNMIRILLA", "IT_MIRILLA");
          ("MUNMETRA", "IT_METRALLETA");
          ("GRANADAS", "IT_GRANADA");
          ("MUNARPON", "IT_ARPON");
        ]

let disguise items =
  Option.map
    (fun fields ->
      {
        look = Option.value (Script.word fields "DISFRAZ") ~default:"ESPIAA";
        begins =
          Option.value (Script.number fields "EMPIEZADISFRAZADO") ~default:0.
          > 0.;
      })
    (action items "ACSERESPIA")

(* The four ways a lone soldier behaves: [2], he goes to see what he heard. *)
let role items =
  let soldier =
    List.find_map
      (fun (name, leaves) ->
        Option.map (fun fields -> (fields, leaves)) (action items name))
      [
        ("ACBAP1", false);
        ("ACBANPE1", false);
        ("ACBAP2", true);
        ("ACBANPE2", true);
      ]
  in
  match
    (Option.map String.uppercase_ascii (Script.word items "CLASS"), soldier)
  with
  | Some "BICHOALIADO", _ -> Commando
  | _, Some (fields, leaves) ->
      let threshold =
        Option.value
          (Script.number fields "NERVIOSISMO")
          ~default:usual_threshold
      in
      let shooting = Option.value (action items "ACDISPARAR") ~default:[] in
      Soldier
        {
          temper = Nervous (Float.to_int threshold);
          leaves;
          weapon = weapon (Script.word shooting "TIPOARMA");
          patrol = None;
        }
  | _, None when Option.is_some (action items "ACMETRALLERO") ->
      Soldier
        {
          temper = At_sight { settles = 20 };
          leaves = false;
          weapon = Nest;
          patrol = None;
        }
  | _, None -> (
      match (action items "ACBARRILEXPL", action items "ACEXPLOTACASA") with
      | Some _, _ -> Barrel
      | None, Some fields -> station fields
      | None, None -> (
          match action items "ACCASA" with
          | Some fields -> house items fields
          | None -> (
              match lying items with
              | Some thing -> Thing thing
              | None -> Option.value (vehicle items) ~default:Scenery)))

let eyes ~sight ~about =
  let usual = Watch.usual in
  let or_usual fields name usual =
    Option.value (Script.number fields name) ~default:usual
  in
  {
    Watch.range =
      (match Script.number sight "MOD" with
      | Some half -> 2. *. half
      | None -> usual.range);
    angle = or_usual sight "ANG" usual.angle;
    sweep =
      (match about with
      | Some fields -> or_usual fields "ANGBARRIDO" usual.sweep
      | None -> 0.);
    period =
      (match about with
      | Some fields -> or_usual fields "DEMORA" usual.period
      | None -> usual.period);
  }

(* [Vista02], a shape of its own, as a gun's is, is not read yet. *)
let watch items ~name =
  match Script.anywhere items "VISTA" with
  | Some (List [ Word kind; List sight ])
    when String.equal (String.uppercase_ascii kind) "VISTA01" ->
      Some (Watch.make (eyes ~sight ~about:(action items "ACVIGILAR")) ~name)
  | Some (List _ | Word _) | None -> None

(* By his name and where he begins: not every one has a name. *)
let name_of items ~(at : Place.t) =
  Printf.sprintf "%s %g %g" (name items) at.x at.y

let thing items ~at =
  let angle = angle items in
  let role = role items in
  let animation =
    Option.bind (Script.list items "GRAPH") (fun graph ->
        Script.word graph "ANIM")
  in
  let one animation =
    let walk =
      match first_route items "PATRULLA" with
      | None -> Walk.standing at ~angle
      | Some route -> walk route ~from:at ~angle
    in
    let watch =
      match role with
      | Commando -> None
      | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
      | Scenery ->
          watch items ~name:(name_of items ~at)
    in
    {
      name = name items;
      animation;
      role;
      gait = Walking;
      run = run_of items;
      walk;
      watch;
      holds = [];
      rounds = rounds items;
      disguise = disguise items;
    }
  in
  match (animation, role) with
  | Some animation, _ -> Some (one animation)
  (* The map shows it. *)
  | None, (Station _ | House _) -> Some (one "")
  | None, (Commando | Soldier _ | Barrel | Vehicle _ | Decoy | Thing _ | Scenery)
    ->
      None

(* [$Angulo] in a macro is the [.Angulo] of the thing that uses it, or what the
   macro's own list of variables gives: [CAngulo.0] is a text, by its first
   letter, called Angulo and 0 unless it is said. *)
let filled_in macro ~by =
  let defaults =
    List.filter_map
      (function
        | Script.List _ -> None
        | Word variable -> (
            match String.index_opt variable '.' with
            | Some dot when dot > 0 ->
                let name = String.sub variable 1 (dot - 1) in
                let from = dot + 1 in
                let value =
                  String.sub variable from (String.length variable - from)
                in
                Some (String.uppercase_ascii name, Script.Word value)
            | Some _ | None -> None))
      (Option.value (Script.list macro "VARIABLES") ~default:[])
  in
  let rec fill item =
    match item with
    | Script.List items -> Some (Script.List (List.filter_map fill items))
    | Word word when String.starts_with ~prefix:"$" word -> (
        let name = String.sub word 1 (String.length word - 1) in
        match Script.field by name with
        | Some value -> Some value
        | None -> List.assoc_opt (String.uppercase_ascii name) defaults)
    | Word _ -> Some item
  in
  List.filter_map fill macro

let script ~file text =
  Result.map_error
    (fun error -> Bad_script { file; error })
    (Script.of_string text)

(* The mark on a spot the player has chosen to watch: in every mission's script,
   but seen only once it is placed. *)
let unseen name = String.equal (String.uppercase_ascii name) "TESTIGO"

(* All that is said of a thing but who is in it. *)
let rec alone = function
  | Script.Word name :: Script.List _ :: rest
    when String.equal (String.uppercase_ascii name) ".ELEMENTOS" ->
      alone rest
  | item :: rest -> item :: alone rest
  | [] -> []

let rec element ~macro ?holder items =
  let at =
    match holder with Some at -> Some at | None -> Script.place items "XYZ"
  in
  let holding ~at = function
    | [] -> Ok []
    | (first : one) :: rest ->
        let* holds =
          List.fold_left
            (fun held inner ->
              let* held = held in
              let* ones = element ~macro ~holder:at inner in
              Ok (held @ ones))
            (Ok []) (lists items "ELEMENTOS")
        in
        Ok ({ first with holds } :: rest)
  in
  match (at, Script.word items "MACRO") with
  | Some _, Some name when unseen name -> Ok []
  (* Carried by another, or nowhere yet. *)
  | None, _ -> Ok []
  | Some at, None -> holding ~at (Option.to_list (thing (alone items) ~at))
  | Some at, Some name -> (
      match macro name with
      | None -> Error (No_macro name)
      | Some text ->
          let* common = script ~file:name text in
          let common = filled_in common ~by:items in
          (* Who is in it, as a gunner at a gun, is where it is and faces as
             it does. *)
          let within =
            List.filter_map
              (function
                | Script.Word _ -> None
                | List inner ->
                    thing
                      (inner
                      @ [
                          Script.Word ".ANGULO";
                          Word (string_of_float (angle items));
                        ])
                      ~at)
              (Option.value (Script.list common "ELEMENTOS") ~default:[])
          in
          let* ones =
            holding ~at
              (Option.to_list (thing (alone items @ alone common) ~at))
          in
          Ok (ones @ within))

(* One that never stops takes nobody prisoner: it shoots. *)
let patrol_temper items ~corporal =
  match Script.number items "NONSTOP" with
  | Some nonstop when nonstop > 0. ->
      Mind.Patient { moves = 0; approaches = false }
  | Some _ | None ->
      let moves =
        Option.value (Script.number items "TOLERANCIA") ~default:100.
      in
      Patient { moves = Float.to_int moves; approaches = corporal }

let patrol items =
  match (Script.place items "XYZ", first_route items "RUTADEF") with
  | None, _ | _, None -> []
  | Some at, Some route ->
      let count =
        match Script.number items "NSOLDIERS" with
        | Some count -> Float.to_int count
        | None -> 1
      in
      let angle = angle items *. Float.pi /. 180. in
      List.filter_map
        (fun place ->
          let behind = patrol_spacing *. float_of_int place in
          let from =
            {
              at with
              Place.x = at.Place.x -. (behind *. cos angle);
              y = at.y -. (behind *. sin angle);
            }
          in
          Option.map
            (fun animation ->
              {
                name = name items;
                animation;
                role =
                  Soldier
                    {
                      temper = patrol_temper items ~corporal:(place = 0);
                      leaves = true;
                      weapon =
                        weapon
                          (Script.word items
                             (if place = 0 then "DISPARARCABO"
                              else "DISPARARSOLDADO"));
                      patrol = Some (name_of items ~at);
                    };
                gait = Walking;
                run = run_of items;
                holds = [];
                rounds = [];
                disguise = None;
                watch =
                  Some
                    (Watch.make
                       (eyes ~sight:[]
                          ~about:
                            (Some
                               (Option.value
                                  (Script.list items "VIGILARDEF")
                                  ~default:[])))
                       ~name:(name_of items ~at:from));
                walk =
                  walk route ~from
                    ~angle:
                      (Option.value (Script.number items "ANGULO") ~default:0.);
              })
            (Script.word items
               (if place = 0 then "ANIMCABO" else "ANIMSOLDADO")))
        (List.init (Int.max 0 count) Fun.id)

let item fields =
  Option.map
    (fun kind ->
      {
        kind = String.uppercase_ascii kind;
        at_hand =
          (match
             Option.map String.uppercase_ascii (Script.word fields "DISPONIBLE")
           with
          | Some "NO" -> false
          | Some _ | None -> true);
      })
    (Script.word fields "TOKEN")

(* [SUBINTERFACEALIADO] is one man's; the others are of things he uses. *)
let knapsack = function
  | [ Script.Word kind; Script.List fields ]
    when String.equal (String.uppercase_ascii kind) "SUBINTERFACEALIADO" ->
      Some (name fields, List.filter_map item (lists fields "ITEMS"))
  | _ -> None

let pair items name =
  match Script.list items name with
  | Some [ Word x; Word y ] -> (
      match (float_of_string_opt x, float_of_string_opt y) with
      | Some x, Some y -> Some (x, y)
      | Some _, None | None, _ -> None)
  | _ -> None

let notebook fields =
  match
    (Script.word fields "BITMAP", Script.number fields "SCALE", pair fields "XY")
  with
  | Some picture, Some scale, Some (x, y) -> Some { picture; scale; x; y }
  | _ -> None

let of_string ~macro text =
  let* items = script ~file:"the mission" text in
  let* mission =
    match items with
    | [ Word _; List mission ] -> Ok mission
    | _ -> Error Not_a_mission
  in
  let patrols = List.concat_map patrol (lists mission "PATRULLAS") in
  let rec elements read = function
    | [] -> Ok (List.concat (List.rev read))
    | items :: rest ->
        let* ones = element ~macro items in
        elements (ones :: read) rest
  in
  let* things = elements [] (lists mission "ELEMENTOS") in
  let interface = Option.value (Script.list mission "INTERFACE") ~default:[] in
  let targets =
    lists
      (Option.value (Script.list mission "INTENDENCIAINFO") ~default:[])
      "OBJETIVOS"
  in
  let file kind =
    Option.bind (Script.list mission "DATOSFICHEROSMISION") (fun fields ->
        Script.word fields kind)
  in
  Ok
    {
      ones = patrols @ things;
      objectives =
        List.filter_map
          (fun fields ->
            Option.map String.uppercase_ascii (Script.word fields "OBJETIVO"))
          targets;
      knapsacks = List.filter_map knapsack (lists interface "SUBINTERFACES");
      notebook = Option.bind (Script.list mission "MAP") notebook;
      briefing =
        Option.bind (Script.list mission "BRIEFING") (fun fields ->
            Script.word fields "TEXTOS");
      tips = file "BOXTOOLTIP";
      volumes = file "VOLUMENES";
      sectors = file "SECTORES";
      pictures = file "WADMAP";
      intro = file "INTROSCRIPT";
      start =
        Option.map
          (fun (x, y) -> (Float.to_int x, Float.to_int y))
          (pair mission "XY");
    }
