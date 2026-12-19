module Place = Formats.Place
module Script = Formats.Script

type gait = Walking | Running | Crawling

type one = {
  name : string;
  animation : string;
  ours : bool;
  gait : gait;
  run : float;
  walk : Walk.t;
  watch : Watch.t option;
}

type item = { kind : string; at_hand : bool }
type t = { ones : one list; knapsacks : (string * item list) list }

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

(* The fields of a soldier's way of looking about, [AcVigilar]. *)
let rec looking_about items =
  let is_it name = String.equal (String.uppercase_ascii name) "ACVIGILAR" in
  match items with
  | Script.Word name :: Script.List fields :: _ when is_it name -> Some fields
  | Script.List inner :: rest -> (
      match looking_about inner with
      | Some fields -> Some fields
      | None -> looking_about rest)
  | Word _ :: rest -> looking_about rest
  | [] -> None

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
      Some (Watch.make (eyes ~sight ~about:(looking_about items)) ~name)
  | Some (List _ | Word _) | None -> None

(* By his name and where he begins: not every one has a name. *)
let name_of items ~(at : Place.t) =
  Printf.sprintf "%s %g %g" (name items) at.x at.y

let thing items ~at =
  let angle = angle items in
  Option.map
    (fun animation ->
      let walk =
        match first_route items "PATRULLA" with
        | None -> Walk.standing at ~angle
        | Some route -> walk route ~from:at ~angle
      in
      let ours =
        match Script.word items "CLASS" with
        | Some name -> String.equal (String.uppercase_ascii name) "BICHOALIADO"
        | None -> false
      in
      let watch =
        if ours then None else watch items ~name:(name_of items ~at)
      in
      {
        name = name items;
        animation;
        ours;
        gait = Walking;
        run = run_of items;
        walk;
        watch;
      })
    (Option.bind (Script.list items "GRAPH") (fun graph ->
         Script.word graph "ANIM"))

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

let element ~macro items =
  match (Script.place items "XYZ", Script.word items "MACRO") with
  | Some _, Some name when unseen name -> Ok []
  (* Carried by another, or nowhere yet. *)
  | None, _ -> Ok []
  | Some at, None -> Ok (Option.to_list (thing items ~at))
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
          Ok (Option.to_list (thing (items @ common) ~at) @ within))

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
                ours = false;
                gait = Walking;
                run = run_of items;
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

let lists items name =
  List.filter_map
    (function Script.List items -> Some items | Word _ -> None)
    (Option.value (Script.list items name) ~default:[])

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
  Ok
    {
      ones = patrols @ things;
      knapsacks = List.filter_map knapsack (lists interface "SUBINTERFACES");
    }
