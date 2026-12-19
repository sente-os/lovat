module Place = Formats.Place
module Script = Formats.Script

type gait = Walking | Running | Crawling

type weapon =
  | Rifle
  | Pistol
  | Machine_gun
  | Nest
  | Bunker of { far : float }
  | Turret
  | Nothing

type seat = { ahead : float; aside : float; out : float }

type outline =
  | Round of float
  | Box of { ahead : float; behind : float; aside : float }

type blast = By_bomb | By_little | By_shell | By_vehicle | By_house

type drive =
  | Rowed
  | Driven of { reverses : float }
  | Tracked of { reverses : float }
  | Motorcycle
  | Launch
  | Submarine
  | Railed of { gains : float }
  | Cabin of { ends : Place.t * Place.t; after : int }
  | Flown of flight
  | Fixed of { turns : float }

and flight =
  | Straight_up
  | Along of {
      run : int;
      fast : float;
      climb : float;
      highest : float;
      no_further : float;
    }

type shot = Bullets of { count : int; arc : float } | Shell | Torpedo

type fitting = {
  looks : string;
  pose : string option;
  off : Place.t;
  shadow : bool;
}

type turret = {
  shot : shot;
  rests : int;
  nearest : float;
  farthest : float;
  looks : string;
  ahead : float;
  above : float;
  stops : bool;
}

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
  needs : string option;
  turret : turret option;
  shares : bool;
  fittings : fitting list;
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
type shape = Ring of float | Walls of (float * float) list list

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
      shape : shape;
      radius : float;
      damage : int;
      lasts : int;
      ruin : Formats.Volumes.swap list;
      falls_to : blast list;
      blast : blast;
      sends : string option;
      after : string option;
      relays : string option;
    }
  | Vehicle of vehicle
  | House of {
      hides : bool;
      jail : bool;
      reserve : int;
      building : string option;
      box : int * int * int * int;
    }
  | Decoy
  | Thing of thing
  | Dog of { master : string option; barks : bool }
  | Device of {
      does : Device.t;
      explodes : explosion option;
      slide : Device.slide option;
    }
  | Wagon of { behind : string; by : float; damage : int }
  | Scenery

type disguise = { look : string; begins : bool }

type job =
  | Engineer of {
      spot : Place.t;
      switch : string;
      calls : string;
      off : string option;
    }
  | Keeper of { barriers : string list; control : string option }
  | Answers_telephone of { waits : int }
  | Follows of { whom : string; behind : float; slack : float }
  | Listens of string
  | Crew

type duty = {
  inside : string option;
  wakes : string list;
  ways : Route.t list;
  column : int;
  remade : bool;
}

let at_large =
  { inside = None; wakes = []; ways = []; column = 0; remade = false }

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
  skills : string list;
  duty : duty;
  captive : bool;
  job : job option;
  tip : string option;
  picked : (int * int * int * int) option;
}

let ours_by = function
  | Commando -> true
  | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let ours one = ours_by one.role

type item = { kind : string; at_hand : bool }
type notebook = { picture : string; scale : float; x : float; y : float }
type alarm = { zone : string; event : string; blasts : bool }

type trip = {
  at : float * float;
  called : string;
  whom : string list;
  event : string;
  one_way : bool;
  its_own : bool;
}

type escape = { vehicle : string; point : (float * float) option }

type t = {
  number : int;
  ones : one list;
  objectives : string list;
  escape : escape option;
  point : (float * float) option;
  par : int;
  alarms : alarm list;
  trips : trip list;
  strong : string list;
  sparks : string list;
  pale : bool;
  falls : Formats.Volumes.swap list;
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
    number = 0;
    ones = [];
    objectives = [];
    escape = None;
    point = None;
    par = 3000;
    alarms = [];
    trips = [];
    strong = [];
    sparks = [];
    pale = false;
    falls = [];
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

(* One behind another. In the original a patrol's places are 40 one way and 30
   the other: a guess, that 40 is the way they march. *)
let patrol_spacing = 40.

let name items =
  String.uppercase_ascii (Option.value (Script.word items "TOKEN") ~default:"")

let routes items name =
  match Script.anywhere items name with
  | Some (List routes) ->
      List.filter_map
        (function
          | Script.List route -> Some (Route.of_script route) | Word _ -> None)
        routes
  | Some (Word _) | None -> []

let angle items = Option.value (Script.number items "ANGULO") ~default:0.

(* Of the player's men, by the names the original's scripts give them. *)
let run_of items = match name items with "COMANDO" | "CONDUC" -> 6. | _ -> 5.
let action = Fields.action

(* Those whose script names none shoot rifles. *)
let weapon name =
  match Option.map String.uppercase_ascii name with
  | Some "METRALLETA" -> Machine_gun
  | Some "PISTOLA" -> Pistol
  | Some _ | None -> Rifle

(* How nervous one must be to shoot, where the script says nothing. *)
let usual_threshold = 50.
let lists = Fields.lists

(* What blows it up, at the first. In the original each has a count, which is
   always 1, or less for never, and a list changes only the kinds it names. *)
let falls_to fields ~usual =
  let hits = Option.value (Script.list fields "IMPACTOS") ~default:[] in
  List.filter_map
    (fun (name, blast) ->
      let falls =
        match Script.number hits name with
        | Some count -> count > 0.
        | None -> List.mem blast usual
      in
      if falls then Some blast else None)
    [
      ("BOMBA", By_bomb);
      ("EXPLOSIONMENOR", By_little);
      ("PEPINAZOTANQUE", By_shell);
      ("EXPLOTAVEH", By_vehicle);
      ("EXPLOTACASA", By_house);
    ]

let ring items =
  match Script.anywhere items "R" with
  | Some (Word word) -> float_of_string_opt word
  | Some (List _) | None -> None

let corners items =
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

(* Its outline is a ring, or corners round its middle. *)
let outline items =
  let corners = corners items in
  let most of_corner =
    List.fold_left
      (fun far corner -> Float.max far (of_corner corner))
      0. corners
  in
  match corners with
  | [] -> Round (Option.value (ring items) ~default:30.)
  | _ :: _ ->
      Box
        {
          ahead = most fst;
          behind = most (fun (x, _) -> -.x);
          aside = most (fun (_, y) -> Float.abs y);
        }

(* A machine that stands differs from a building in what brings it down. *)
(* Neither solid nor said to feel explosions: such a thing goes off when the
   mission has it do so, and no bomb beside it counts. That being on the list
   CHOC is what makes one solid is a guess, but it parts them rightly in every
   mission. *)
let feels_blasts items =
  let solid =
    match Script.field items "LISTAS" with
    | None -> true
    | Some list ->
        let is_solid = function
          | Script.Word word ->
              String.equal (String.uppercase_ascii word) "CHOC"
          | List _ -> false
        in
        List.exists is_solid
          (match list with List words -> words | Word _ -> [ list ])
  in
  solid
  || Option.fold (Script.number items "DETECTAEXPLOSION") ~none:true
       ~some:(fun feels -> feels > 0.)

let station items fields ~building =
  let number name usual =
    Option.value (Script.number fields name) ~default:usual
  in
  let swap fields =
    Option.map
      (fun volume ->
        {
          Formats.Volumes.volume;
          pictures = Fields.pictures fields "TILES";
          only = None;
        })
      (Script.word fields "MAPA")
  in
  let stands = Option.value (Script.list items "VOLCOLISION") ~default:[] in
  Station
    {
      shape =
        (match corners stands with
        | [] -> Ring (Option.value (ring stands) ~default:10.)
        | corners -> Walls [ corners ]);
      radius = number "RADIO" 100.;
      damage = Float.to_int (number "DANO" 0.);
      lasts = Float.to_int (number "TIEMPO" 48.);
      ruin = List.filter_map swap (lists fields "CAMBIATILES");
      falls_to =
        (if not (feels_blasts items) then []
         else
           falls_to fields
             ~usual:
               (if building then [ By_bomb; By_little; By_shell ]
                else [ By_bomb; By_little ]));
      blast = (if building then By_house else By_vehicle);
      sends = Fields.name fields "EVENTO";
      after = Fields.name fields "EVENTOCTILES";
      relays =
        Option.bind (action items "ACTRANSMITEIMPACTO") (fun fields ->
            Fields.name fields "CEREBRO");
    }

let explosion fields =
  let number = Fields.number fields in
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
    falls_to = falls_to fields ~usual:[ By_bomb; By_little ];
    burning = Float.to_int (number "TIEMPO" ~usual:48.);
    reach = number "RADIO" ~usual:100.;
    harm = Float.to_int (number "DANO" ~usual:0.);
  }

(* The gun on it. *)
let turret items ~stops =
  Option.map
    (fun fields ->
      let number = Fields.number fields in
      let shows = Option.value (Script.list fields "TORRETA") ~default:[] in
      {
        shot =
          (match Fields.name fields "TIPODISPARO" with
          | Some "CANON" -> Shell
          | Some _ | None ->
              (* In the original an even burst has one bullet more. *)
              let count = Float.to_int (number "RAFAGA" ~usual:10.) in
              Bullets
                { count = count lor 1; arc = number "ARCO" ~usual:15. /. 2. });
        rests = Float.to_int (number "RECARGA" ~usual:20.);
        nearest = number "ALCANCEMINIMO" ~usual:100.;
        farthest = 1000.;
        looks = Option.value (Script.word shows "ANIM") ~default:"";
        ahead =
          Option.fold (Script.place shows "POSICION") ~none:0.
            ~some:(fun (at : Place.t) -> at.x);
        above =
          Option.fold (Script.place shows "POSICION") ~none:30.
            ~some:(fun (at : Place.t) -> at.z);
        stops;
      })
    (action items "ACTORRETA")

let anywhere items name =
  match Script.anywhere items name with
  | Some (Word word) -> float_of_string_opt word
  | Some (List _) | None -> None

(* How it moves, by the name of its motor. *)
let drive items ~kind =
  let reverses = Option.value (anywhere items "ANGREV") ~default:150. in
  let motor =
    Option.bind (Script.list items "ORGANOS") (fun organs ->
        Option.bind (Script.list organs "MOTOR") (function
          | Script.Word name :: _ -> Some (String.uppercase_ascii name)
          | List _ :: _ | [] -> None))
  in
  match (kind, motor, Fields.action items "ACSHUTTLE") with
  | Some "BALSA", _, _ -> Some Rowed
  | _, _, Some fields -> (
      match Fields.places fields "RAIL" with
      | [ one; other ] ->
          let after = Fields.whole fields "AUTOGO" ~usual:40 in
          Some (Cabin { ends = (one, other); after })
      | _ -> None)
  | Some "AIRE", _, _ ->
      Some
        (Flown
           (match Fields.action items "ACAVIONA4" with
           | None -> Straight_up
           | Some fields ->
               let number = Fields.number fields in
               Along
                 {
                   run = Fields.whole fields "ARRANCADA" ~usual:30;
                   fast = number "VELMAX" ~usual:20.;
                   climb = number "MAXIMAALTURA" ~usual:130. /. 260.;
                   highest = number "MAXIMAALTURA" ~usual:130.;
                   no_further =
                     Option.fold (Script.place fields "PUNTOFINAL")
                       ~none:Float.neg_infinity ~some:(fun (at : Place.t) ->
                         at.x);
                 }))
  | _, Some "MOTORTANQUE", _ -> Some (Tracked { reverses })
  | _, Some "MOTORCICLO", _ -> Some Motorcycle
  | _, Some ("MOTORLANCHA" | "MOTORBALSA"), _ -> Some Launch
  | _, Some "MOTORSUB", _ -> Some Submarine
  | _, Some "MOTORRAIL", _ ->
      Some
        (Railed
           { gains = Option.value (anywhere items "INERCIAS") ~default:0.25 })
  | _, Some "MOTORAUTO", _ -> Some (Driven { reverses })
  | Some "TIERRA", _, _ -> Some (Driven { reverses = 110. })
  | _, (Some _ | None), None -> None

let seat fields =
  Option.map
    (fun (at : Place.t) ->
      {
        ahead = at.x;
        aside = at.y;
        out = Fields.number fields "ANGULOSALIDA" ~usual:0.;
      })
    (Script.place fields "ENTRADA")

(* A gun that stands is a vehicle that goes nowhere. *)
let standing_gun items =
  let turret fields ~shot ~rests ~nearest ~farthest =
    {
      shot;
      rests = Fields.whole fields "TIEMPO_RECARGA" ~usual:rests;
      nearest = Fields.number fields "ALCANCE_MINIMO" ~usual:nearest;
      farthest = Fields.number fields "RADIO_DE_ACCION" ~usual:farthest;
      looks = "";
      ahead = 0.;
      above = 25.;
      stops = false;
    }
  in
  match (action items "ACCANON", action items "ACNIDOMETRALLETA") with
  | Some fields, _ ->
      Some
        ( turret fields ~shot:Shell ~rests:20 ~nearest:200. ~farthest:800.,
          Fields.number fields "GIRO" ~usual:90.,
          Fields.number fields "TORRE" ~usual:60. )
  | None, Some fields ->
      Some
        ( turret fields
            ~shot:(Bullets { count = 10; arc = 0. })
            ~rests:10 ~nearest:0. ~farthest:600.,
          180.,
          10. )
  | None, None -> None

(* Pictures of its own that go with it, as an aeroplane's airscrews. *)
let fittings items =
  let one ~shadow fields =
    Option.map
      (fun looks ->
        {
          looks;
          shadow;
          pose = Script.word fields "SEQUENCE";
          off =
            Option.value
              (Script.place fields "PUNTOANIMACION")
              ~default:{ Place.x = 0.; y = 0.; z = 0. };
        })
      (Script.word fields "ANIM")
  in
  let all fields = lists fields "ANIMACIONES" in
  match (action items "ACAVIONA4", action items "ACSUBMARINO") with
  | Some fields, _ ->
      (* An aeroplane's shadow is the first. *)
      List.mapi (fun n -> one ~shadow:(n = 0)) (all fields)
      |> List.filter_map Fun.id
  | None, Some fields -> List.filter_map (one ~shadow:false) (all fields)
  | None, None -> []

(* The submarine's torpedoes are its gun. *)
let tubes items =
  Option.map
    (fun _ ->
      {
        shot = Torpedo;
        rests = 0;
        nearest = 0.;
        farthest = Float.infinity;
        looks = "";
        ahead = 0.;
        above = 0.;
        stops = true;
      })
    (action items "ACSUBMARINO")

let vehicle items =
  let make drive ~fields ~turret ~seats ~needs =
    let number = Fields.number fields in
    Vehicle
      {
        drive;
        speed = number "NORMALVEL" ~usual:5.;
        fast = number "FASTVEL" ~usual:10.;
        outline =
          outline (Option.value (Script.list items "VOLCOLISION") ~default:[]);
        covered = Option.is_none (action items "ACVEHDESCUBIERTO");
        crushes =
          (if number "ATROPELLA" ~usual:1. > 0. then
             Some (Float.to_int (number "FUERZA" ~usual:0.))
           else None);
        explodes = Option.map explosion (action items "ACEXPLOTAVEH");
        seats;
        called = Option.value (Script.word items "TIP") ~default:"";
        needs;
        turret;
        shares = Fields.is_on fields "REPARTEIMPACTO";
        fittings = fittings items;
      }
  in
  match (action items "ACTREN", standing_gun items) with
  | Some _, _ ->
      let fields = Option.value (action items "ACEMBISTE") ~default:[] in
      Some
        (make
           (Railed
              { gains = Option.value (anywhere items "INERCIAS") ~default:0.25 })
           ~fields ~turret:None ~seats:[] ~needs:None)
  | None, Some (turret, turns, behind) ->
      Some
        (make
           (Fixed { turns })
           ~fields:[] ~turret:(Some turret)
           ~seats:[ { ahead = -.behind; aside = 0.; out = 180. } ]
           ~needs:(Some "ARMA_ESTATICA"))
  | None, None ->
      let fields =
        List.find_map (action items) [ "ACPILOTAJE"; "ACAVIONA4"; "ACCLANCHA" ]
      in
      Option.bind fields (fun fields ->
          let kind = Fields.name fields "TIPOVEH" in
          Option.map
            (fun drive ->
              make drive ~fields
                ~turret:
                  (match tubes items with
                  | Some _ as tubes -> tubes
                  | None ->
                      turret items ~stops:(Fields.is_on fields "PARAYDISPARA"))
                ~seats:(List.filter_map seat (lists fields "INFO"))
                ~needs:
                  (match kind with
                  | Some ("TIERRA" | "AGUA" | "AIRE" | "BALSA") -> kind
                  | Some _ | None -> None))
            (drive items ~kind))

(* Where a click is on it, as its script has it. *)
let picked items =
  match
    List.filter_map
      (function Script.Word word -> int_of_string_opt word | List _ -> None)
      (Option.value (Script.list items "BOXSELECCIONREL") ~default:[])
  with
  | [ left; top; width; height ] -> Some (left, top, width, height)
  | _ -> None

let house items fields =
  let number name = Option.value (Script.number fields name) ~default:0. in
  House
    {
      hides = number "CARCEL" <= 0. && number "NUMREGENSOLDIERS" <= 0.;
      jail = number "CARCEL" > 0.;
      reserve = Float.to_int (number "NUMREGENSOLDIERS");
      building =
        Option.map String.uppercase_ascii
          (Option.bind (action items "ACCASALOGICA") (fun fields ->
               Script.word fields "TOKENCASA"));
      box = Option.value (picked items) ~default:(-15, -55, 31, 50);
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
  | None when Option.is_some (tubes items) ->
      [ ("TORPEDO", List.length (fittings items)) ]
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

(* Soldiers who do not walk about and look for anybody. *)
let posted items =
  let does name = Option.is_some (action items name) in
  let soldier ?(settles = 20) weapon =
    Soldier
      { temper = At_sight { settles }; leaves = false; weapon; patrol = None }
  in
  if does "ACMETRALLERO" || does "ACCANONERO" then Some (soldier Nest)
  else if does "ACCTANQUE" then Some (soldier ~settles:1 Turret)
  else if
    does "ACINGENIERO10" || does "ACALEMAN"
    (* Whoever only steers what he is in, as a ship's captain. *)
    || (does "ACUSAHAB" && does "ACPATRULLA")
  then
    Some
      (Soldier
         {
           (* He has no mind of his own. *)
           temper = Nervous 0;
           leaves = false;
           weapon = Nothing;
           patrol = None;
         })
  else None

let dog items =
  Option.map
    (fun fields ->
      Dog
        {
          master = Fields.name fields "AMO";
          barks = Fields.is_on fields "LADRADOR";
        })
    (action items "ACPERRO")

let wagon items =
  Option.bind (action items "ACLAPA") (fun fields ->
      Option.map
        (fun behind ->
          Wagon
            {
              behind;
              by =
                Option.fold (Script.place fields "DIST") ~none:0.
                  ~some:(fun (at : Place.t) -> at.x);
              damage = Fields.whole fields "FUERZA" ~usual:200;
            })
        (Fields.name fields "PROPIETARIO"))

let device items =
  Option.map
    (fun does ->
      Device
        {
          does;
          explodes = Option.map explosion (action items "ACEXPLOTAVEH");
          slide = Device.slide items;
        })
    (Device.of_script items)

(* What it is, the first of these that it is. *)
let thing_role items =
  let is name make = Option.map make (action items name) in
  let first =
    List.find_map
      (fun kind -> kind ())
      [
        (fun () -> is "ACBARRILEXPL" (fun _ -> Barrel));
        (fun () -> is "ACEXPLOTACASA" (station items ~building:true));
        (fun () -> is "ACEXPLOTAESTATICO" (station items ~building:false));
        (fun () -> dog items);
        (fun () -> wagon items);
        (fun () -> device items);
        (fun () -> is "ACCASA" (house items));
        (fun () -> Option.map (fun thing -> Thing thing) (lying items));
        (fun () -> vehicle items);
      ]
  in
  Option.value first ~default:Scenery

(* What some do besides. *)
let job items =
  let number fields name = Fields.whole fields name in
  List.find_map
    (fun (name, job) -> Option.bind (action items name) job)
    [
      ( "ACINGENIERO10",
        fun fields ->
          match
            ( Script.place fields "XYZPUNTOPONERBOMBA",
              Fields.name fields "TOKENINTERRUPTOR" )
          with
          | Some spot, Some switch ->
              Some
                (Engineer
                   {
                     spot;
                     switch;
                     calls =
                       Option.value
                         (Fields.name fields "EVENTOPELIGRO")
                         ~default:"IPEL";
                     off = Fields.name fields "EVENTOYANOHACEFALTA";
                   })
          | Some _, None | None, _ -> None );
      ( "ACCONTROLADORBARRERA",
        fun fields ->
          Some
            (Keeper
               {
                 barriers =
                   Fields.names fields "BARRERA"
                   @ Fields.names fields "BARRERA2";
                 control = Fields.name fields "CONTROL";
               }) );
      ( "ACCONTINTERFONO",
        fun fields ->
          Some (Answers_telephone { waits = number fields "ESPERA" ~usual:50 })
      );
      ( "ACSEGUIR",
        fun fields ->
          Option.map
            (fun whom ->
              Follows
                {
                  whom;
                  behind = Fields.number fields "DELTAX" ~usual:30.;
                  slack = Fields.number fields "MAXDISTANCE" ~usual:60.;
                })
            (Fields.name fields "TARGET") );
      ( "ACSENSORSONIDO",
        fun fields ->
          Option.map (fun event -> Listens event) (Fields.name fields "EVENT")
      );
      ("ACCLANCHA", fun _ -> Some Crew);
    ]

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
  | _, None -> Option.value (posted items) ~default:(thing_role items)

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

(* The player's, and the prisoners he is to free. *)
let is_captive items =
  let name = name items in
  String.starts_with ~prefix:"PRESO" name || String.equal name "PILOTO"

let duty items ~holder ~ways =
  let answers = Fields.names items "REACTIVIDADES" in
  {
    at_large with
    inside = holder;
    ways =
      List.filter
        (fun (way : Route.t) -> List.exists (String.equal way.called) answers)
        ways;
  }

let thing ?holder items ~at =
  let angle = angle items in
  let job = job items in
  let role =
    match (role items, job) with
    | Scenery, Some (Follows _) -> Commando
    | role, (Some _ | None) -> role
  in
  let animation =
    let of_ fields = Script.word fields "ANIM" in
    match Option.bind (Script.list items "GRAPH") of_ with
    | Some name -> Some name
    | None -> Option.bind (action items "ACGASOLINA12") of_
  in
  let ways = routes items "PATRULLA" in
  let one animation =
    let walk =
      match ways with
      | [] -> Walk.standing at ~angle
      | route :: _ -> Route.follow route ~from:at ~angle
    in
    let watch =
      match role with
      | Commando -> None
      | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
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
      skills =
        Option.fold (action items "ACUSAHAB") ~none:[] ~some:(fun fields ->
            Fields.names fields "HABILIDAD");
      duty = duty items ~holder ~ways;
      captive = ours_by role && is_captive items;
      job;
      tip = Option.map String.uppercase_ascii (Script.word items "TIP");
      picked = picked items;
    }
  in
  match (animation, role) with
  | Some animation, _ -> Some (one animation)
  (* The map shows it, or the one he is in. *)
  | None, (Station _ | House _ | Device _) -> Some (one "")
  | None, (Soldier _ | Dog _) when Option.is_some holder -> Some (one "")
  (* An aeroplane is drawn by what goes with it. *)
  | None, Vehicle { drive = Flown _; _ } -> Some (one "")
  | None, Vehicle _ -> None
  | ( None,
      ( Commando | Soldier _ | Barrel | Decoy | Thing _ | Dog _ | Wagon _
      | Scenery ) ) ->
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

(* A bunker's gun shoots by itself. *)
let bunker items (one : one) =
  match (one.role, action items "ACBUNKER") with
  | Station _, Some _ ->
      let far =
        match one.watch with Some watch -> Watch.range watch | None -> 640.
      in
      [
        { one with watch = None };
        {
          one with
          animation = "";
          role =
            Soldier
              {
                temper = At_sight { settles = 20 };
                leaves = false;
                weapon = Bunker { far };
                patrol = None;
              };
          duty = { one.duty with inside = None };
        };
      ]
  | _, (Some _ | None) -> [ one ]

(* Those in it come after it, each with its name, but for what one carries and
   the bombs in a box. *)
let rec element ~macro ?place ?holder items =
  let at =
    match Script.place items "XYZ" with
    | Some at when Option.is_none place -> Some at
    | Some _ | None -> place
  in
  let holding ~at ~within = function
    | None -> Ok []
    | Some (first : one) -> (
        let carried, inside =
          match first.role with
          | House _ | Vehicle _ | Device { does = Cell _; _ } ->
              (None, Some first.name)
          | Commando | Soldier _ | Barrel | Station _ | Decoy | Thing _ | Dog _
          | Device _ | Wagon _ | Scenery ->
              (Some at, None)
        in
        let* inner =
          List.fold_left
            (fun held inner ->
              let* held = held in
              let place = if Option.is_some carried then carried else None in
              let* ones = element ~macro ?place ?holder:inside inner in
              Ok (held @ ones))
            (Ok []) (lists items "ELEMENTOS")
        in
        match inside with
        | None -> Ok ({ first with holds = inner } :: within)
        | Some _ -> Ok ((first :: inner) @ within))
  in
  match (at, Script.word items "MACRO") with
  | Some _, Some name when unseen name -> Ok []
  | None, None -> Ok []
  (* Where its macro says, as every ladder; else carried by another, or nowhere
     yet. *)
  | None, Some name -> (
      match macro name with
      | None -> Ok []
      | Some text -> (
          let* common = script ~file:name text in
          match Script.place common "XYZ" with
          | None -> Ok []
          | Some place -> element ~macro ~place ?holder items))
  | Some at, None ->
      let alone = alone items in
      let ones =
        Option.fold (thing ?holder alone ~at) ~none:[] ~some:(bunker alone)
      in
      let* held = holding ~at ~within:[] (List.nth_opt ones 0) in
      Ok (held @ List.filteri (fun n _ -> n > 0) ones)
  | Some at, Some name -> (
      match macro name with
      | None -> Error (No_macro name)
      | Some text ->
          let* common = script ~file:name text in
          let common = filled_in common ~by:items in
          let its = alone items @ alone common in
          let ones =
            Option.fold (thing ?holder its ~at) ~none:[] ~some:(bunker its)
          in
          let rides =
            List.exists
              (fun (one : one) ->
                match one.role with
                | Vehicle { drive = Fixed _; _ } -> false
                | Vehicle _ -> true
                | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
                | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
                    false)
              ones
          in
          (* Who is in it is where it is and faces as it does, as a gunner at a
             gun, who stands beside it all the same. *)
          let within =
            List.filter_map
              (function
                | Script.Word _ -> None
                | List inner ->
                    let items =
                      inner
                      @ [
                          Script.Word ".ANGULO";
                          Word (string_of_float (angle items));
                        ]
                    in
                    if rides then
                      thing
                        ~holder:
                          (Option.value (Fields.name its "TOKEN") ~default:"")
                        items ~at
                    else thing items ~at)
              (Option.value (Script.list common "ELEMENTOS") ~default:[])
          in
          let* held = holding ~at ~within (List.nth_opt ones 0) in
          Ok (held @ List.filteri (fun n _ -> n > 0) ones))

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
  let routes = routes items "RUTADEF" in
  let home =
    if Fields.is_on items "STARTATHOME" then Fields.name items "HOME" else None
  in
  match (Script.place items "XYZ", home, routes) with
  | _, _, [] | None, None, _ -> []
  | at, _, route :: _ ->
      let at = Option.value at ~default:{ Place.x = 0.; y = 0.; z = 0. } in
      let count = Fields.whole items "NSOLDIERS" ~usual:1 in
      let angle = angle items *. Float.pi /. 180. in
      let answers = Fields.names items "REACT_EVENTS" in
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
          let corporal = place = 0 in
          let weapon =
            weapon
              (Script.word items
                 (if corporal then "DISPARARCABO" else "DISPARARSOLDADO"))
          in
          let about =
            Option.value (Script.list items "VIGILARDEF") ~default:[]
          in
          Option.map
            (fun animation ->
              {
                name = name items;
                animation;
                role =
                  Soldier
                    {
                      temper = patrol_temper items ~corporal;
                      leaves = true;
                      weapon;
                      patrol = Some (name_of items ~at);
                    };
                gait = Walking;
                run = run_of items;
                holds = [];
                rounds = [];
                disguise = None;
                skills = [];
                captive = false;
                job = None;
                tip = None;
                picked = None;
                duty =
                  {
                    inside = home;
                    wakes = Fields.names items "EXITHOME_EVENTS";
                    ways =
                      route
                      :: List.filter
                           (fun (way : Route.t) ->
                             List.exists (String.equal way.called) answers)
                           routes;
                    column = place;
                    remade = Fields.is_on items "REGENERATEPATROL";
                  };
                watch =
                  Some
                    (Watch.make
                       (eyes ~sight:[] ~about:(Some about))
                       ~name:(name_of items ~at:from));
                walk =
                  Route.follow route ~from
                    ~angle:(Fields.number items "ANGULO" ~usual:0.);
              })
            (Script.word items (if corporal then "ANIMCABO" else "ANIMSOLDADO")))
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

let pair = Fields.pair

let notebook fields =
  match
    (Script.word fields "BITMAP", Script.number fields "SCALE", pair fields "XY")
  with
  | Some picture, Some scale, Some (x, y) -> Some { picture; scale; x; y }
  | _ -> None

let alarms mission =
  let of_list name ~blasts =
    List.concat_map
      (fun fields ->
        match Fields.name fields "ZONA" with
        | Some zone ->
            List.map
              (fun event -> { zone; event; blasts })
              (Fields.names fields "MENSAJE")
        | None -> [])
      (lists mission name)
  in
  of_list "SENSORES_SND_ZONA" ~blasts:false
  @ of_list "SENSORES_EXP_ZONA" ~blasts:true

let trip fields =
  match (pair fields "XY", Fields.name fields "MENS") with
  | Some at, Some event ->
      Some
        {
          at;
          called = String.concat " " (Fields.names fields "ID");
          whom =
            List.filter
              (fun name -> not (String.equal name "*"))
              (Fields.names fields "BICHOS");
          event;
          one_way = Fields.is_on fields "ONEWAY";
          its_own = Fields.is_on fields "MSGABICHO";
        }
  | Some _, None | None, _ -> None

let swap fields =
  Option.map
    (fun volume ->
      {
        Formats.Volumes.volume;
        pictures = Fields.pictures fields "TILES";
        only = None;
      })
    (Fields.name fields "MAP")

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
  let rules =
    Option.value (Script.list mission "INTENDENCIAINFO") ~default:[]
  in
  let scores = Option.value (Script.list rules "PUNTUACIONES") ~default:[] in
  let point = pair rules "PUNTOHUIDA" in
  let file kind =
    Option.bind (Script.list mission "DATOSFICHEROSMISION") (fun fields ->
        Script.word fields kind)
  in
  Ok
    {
      ones = patrols @ things;
      number = Fields.whole mission "INTENDENCIA" ~usual:0;
      objectives =
        List.filter_map
          (fun fields -> Fields.name fields "OBJETIVO")
          (lists rules "OBJETIVOS");
      escape =
        Option.map
          (fun vehicle -> { vehicle; point })
          (Fields.name rules "VEHICULOHUIDA");
      point;
      par = Fields.whole scores "PAR_TICKS" ~usual:3000;
      alarms = alarms mission;
      trips = List.filter_map trip (lists mission "TRIPLINES");
      strong =
        List.filter_map
          (fun fields -> Fields.name fields "MAP")
          (lists mission "CASASFUERTES");
      sparks =
        Option.fold (Script.list mission "CHISPAS") ~none:[]
          ~some:(fun fields -> Fields.names fields "VOLMAPA");
      pale = Fields.whole mission "TIPOTERRENO" ~usual:0 = 1;
      falls = List.filter_map swap (lists mission "AUTOEXPCASAS");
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
