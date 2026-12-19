module Script = Formats.Script
module Place = Formats.Place

type part = float * float
type slide = { picture : string; wide : float * float; high : float }

type t =
  | Switch of { on : string option; off : string option; begins : bool }
  | Works of string
  | Telephone of string
  | Barrier of {
      control : Place.t option;
      part : part option;
      twin : string option;
      automatic : bool;
      volume : string option;
    }
  | Crossing of string
  | Gate of {
      part : part option;
      sends : string option;
      opens : string option;
      shuts : string option;
      deadly : bool;
      unmasks : bool;
      slides : bool;
    }
  | Lock of { part : part option; panels : string list }
  | Bridge of {
      part : part option;
      out : Place.t;
      down : Place.t;
      speed : float;
    }
  | Petrol of {
      part : part option;
      flames : (float * float) list;
      sends : string option;
    }
  | Hollow of { sends : string option; change : Formats.Volumes.swap option }
  | Mine
  | Ladder of { bottom : Place.t; top : Place.t; hangs : bool }
  | Relay of { to_ : string; reach : float }
  | Cell of { gate : string; entry : Place.t; inside : Place.t }
  | Panel

let part fields = Fields.pair fields "XYSECTOR"

let works fields =
  Option.map (fun target -> Works target) (Fields.name fields "OBJETO")

let relay ~to_ items fields =
  let reach =
    match Script.anywhere items "R" with
    | Some (Word word) -> Option.value (float_of_string_opt word) ~default:0.
    | Some (List _) | None -> 0.
  in
  Option.map (fun to_ -> Relay { to_; reach }) (Fields.name fields to_)

let hollow fields =
  let change =
    match
      ( Fields.name fields "VOLUMEN",
        Script.word fields "TILEANTIGUO",
        Script.word fields "TILENUEVO" )
    with
    | Some volume, Some old, Some now ->
        Some { Formats.Volumes.volume; pictures = [ (old, Some now) ] }
    | _ -> None
  in
  Some (Hollow { sends = Fields.name fields "EVENTO"; change })

let gate fields =
  Some
    (Gate
       {
         part = part fields;
         sends =
           (if Fields.is_on fields "ENVIAREVENTO" then
              Fields.name fields "EVENTO"
            else None);
         opens = Fields.name fields "EVENTOABRIR";
         shuts = Fields.name fields "EVENTOCERRAR";
         deadly = Fields.is_on fields "PUERTAMORTAL";
         unmasks = Fields.is_on fields "DESCUBREESPIA";
         slides = Option.is_none (Fields.name fields "EVENTOABRIR");
       })

let between fields one other make =
  match (Script.place fields one, Script.place fields other) with
  | Some one, Some other -> Some (make one other)
  | Some _, None | None, _ -> None

let kinds items =
  [
    ( "ACINTERRUPTOR",
      fun fields ->
        Some
          (Switch
             {
               on = Fields.name fields "EVENTOACT";
               off = Fields.name fields "EVENTODES";
               begins =
                 Option.equal String.equal
                   (Fields.name fields "ESTADOINICIAL")
                   (Some "ACTIVADO");
             }) );
    ("ACINTERRUPTOR12", works);
    ("ACGRIFO12", works);
    ("ACVALVULA15", works);
    ( "ACINTERFONO",
      fun fields ->
        Option.map (fun other -> Telephone other) (Fields.name fields "TOKEN")
    );
    ( "ACBARRERA",
      fun fields ->
        Some
          (Barrier
             {
               control = Script.place fields "XYZCONTROL";
               part = part fields;
               twin = Fields.name fields "BARRERAGEMELA";
               automatic = Fields.is_on fields "AUTOMATICA";
               volume =
                 Option.bind (Fields.action items "ACEXPLOTATILESBARRERA")
                   (fun fields -> Fields.name fields "VOLMAPA");
             }) );
    ( "ACCONTRBARRERATREN",
      fun fields ->
        Option.map
          (fun barrier -> Crossing barrier)
          (Fields.name fields "BARRERA") );
    ("ACPUERTACANDADO", gate);
    ("ACPUERTAANMEVENTO", gate);
    ( "ACHANGAR05",
      fun fields ->
        Some
          (Gate
             {
               part = None;
               sends = None;
               opens = Fields.name fields "EVENTO";
               shuts = None;
               deadly = false;
               unmasks = false;
               slides = true;
             }) );
    ( "ACCONTROLCOMPUERTA",
      fun fields ->
        Some
          (Lock
             { part = part fields; panels = Fields.names fields "PANELTABLE" })
    );
    ( "ACPUENTE12",
      fun fields ->
        between fields "ORIGEN" "DESTINO" (fun out down ->
            Bridge
              {
                part = part fields;
                out;
                down;
                speed = Fields.number fields "VELOCIDAD" ~usual:1.;
              }) );
    ( "ACGASOLINA12",
      fun fields ->
        Some
          (Petrol
             {
               part = part fields;
               flames =
                 List.filter_map
                   (fun flame ->
                     Fields.pair [ Script.Word ".XY"; List flame ] "XY")
                   (Fields.lists fields "LLAMAS");
               sends = Some "BURN";
             }) );
    ("ACSOCAVON", hollow);
    ("ACMINA", fun _ -> Some Mine);
    ( "ACESCALA",
      fun fields ->
        between fields "PUNTOBAJO" "PUNTOALTO" (fun bottom top ->
            Ladder
              {
                bottom;
                top;
                hangs = Fields.number fields "DESENRROLLADA" ~usual:1. > 0.;
              }) );
    ("ACTRANSMITEIMPACTO", relay ~to_:"CEREBRO" items);
    ( "ACCARCELABIERTA",
      fun fields ->
        Option.bind (Fields.name fields "PUERTACANDADO") (fun gate ->
            between fields "XYZENTRADA" "XYZESTANCIA" (fun entry inside ->
                Cell { gate; entry; inside })) );
    ("ACANCHOVARIABLE", fun _ -> Some Panel);
  ]

let of_script items =
  List.find_map
    (fun (name, kind) -> Option.bind (Fields.action items name) kind)
    (kinds items)

let slide items =
  Option.bind (Fields.action items "ACANCHOVARIABLE") (fun fields ->
      Option.map
        (fun picture ->
          {
            picture;
            wide =
              ( Fields.number fields "ANCHOMIN" ~usual:0.,
                Fields.number fields "ANCHOMAX" ~usual:0. );
            high = Fields.number fields "ALTURA" ~usual:0.;
          })
        (Script.word fields "TILE"))

let part_of = function
  | Barrier { part; _ }
  | Gate { part; _ }
  | Lock { part; _ }
  | Bridge { part; _ }
  | Petrol { part; _ } ->
      part
  | Switch _ | Works _ | Telephone _ | Crossing _ | Hollow _ | Mine | Ladder _
  | Relay _ | Cell _ | Panel ->
      None

(* How long a picture of one takes to open is not read from it: a guess. *)
let takes = function
  | Barrier _ | Gate { slides = true; _ } | Lock _ -> 20
  | Gate { slides = false; _ } -> 40
  | Bridge { out; down; speed; _ } ->
      let far = Float.hypot (down.x -. out.x) (down.y -. out.y) in
      Int.max 1 (Float.to_int (Float.ceil (far /. Float.max 0.1 speed)))
  | Petrol _ | Switch _ | Works _ | Telephone _ | Crossing _ | Hollow _ | Mine
  | Ladder _ | Relay _ | Cell _ | Panel ->
      0
