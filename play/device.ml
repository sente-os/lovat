module Script = Formats.Script
module Place = Formats.Place

type part = float * float

type piece = {
  dx : float;
  dy : float;
  from_x : float;
  from_y : float;
  wide : float;
  high : float;
}

type slide = { picture : string; shut : piece; open_ : piece }

let shown { shut; open_; picture = _ } part =
  let on a b = a +. ((b -. a) *. part) in
  {
    dx = on shut.dx open_.dx;
    dy = on shut.dy open_.dy;
    from_x = on shut.from_x open_.from_x;
    from_y = on shut.from_y open_.from_y;
    wide = on shut.wide open_.wide;
    high = on shut.high open_.high;
  }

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
      shown_at : float * float;
    }
  | Hollow of { sends : string option; change : Formats.Volumes.swap option }
  | Mine
  | Fence of { part : part; change : Formats.Volumes.swap }
      (** a panel of wire, until it is cut *)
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
        Some
          {
            Formats.Volumes.volume;
            pictures = [ (old, Some now) ];
            only = None;
          }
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
               shown_at =
                 Option.fold (Script.place fields "PUNTOANIMACION")
                   ~none:(0., 0.) ~some:(fun (at : Formats.Place.t) ->
                     (at.x, at.y));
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

(* The least of each is how it is when it is open, the most when it is shut. *)
let narrows fields =
  let piece end_ =
    let number name ~usual = Fields.number fields (name ^ end_) ~usual in
    let wide = number "ANCHO" ~usual:0. in
    {
      dx = number "DESPX" ~usual:0.;
      dy = number "DESPY" ~usual:0.;
      from_x = number "OFF" ~usual:0.;
      from_y = 0.;
      wide = number "SPRITE" ~usual:wide;
      high = 1000.;
    }
  in
  Option.map
    (fun picture -> { picture; shut = piece "MAX"; open_ = piece "MIN" })
    (Script.word fields "TILE")

(* One that rolls up: each pair is how it is open, and shut. *)
let rolls_up fields =
  let pair name =
    match Script.list fields name with
    | Some [ Word open_; Word shut ] ->
        Option.bind (float_of_string_opt open_) (fun open_ ->
            Option.map (fun shut -> (open_, shut)) (float_of_string_opt shut))
    | Some _ | None -> None
  in
  let wide = Fields.number fields "ANCHOS" ~usual:0. in
  match
    (Script.word fields "TILE", pair "DESPY", pair "OFFY", pair "ALTOS")
  with
  | ( Some picture,
      Some (top, top_shut),
      Some (row, row_shut),
      Some (high, high_shut) ) ->
      let piece dy from_y high =
        {
          dx = Fields.number fields "DESPX" ~usual:0.;
          dy;
          from_x = 0.;
          from_y;
          wide;
          high;
        }
      in
      Some
        {
          picture;
          shut = piece top_shut row_shut high_shut;
          open_ = piece top row high;
        }
  | _ -> None

let slide items =
  match Fields.action items "ACANCHOVARIABLE" with
  | Some fields -> narrows fields
  | None -> Option.bind (Fields.action items "ACSPRITEVAR") rolls_up

let part_of = function
  | Barrier { part; _ }
  | Gate { part; _ }
  | Lock { part; _ }
  | Bridge { part; _ }
  | Petrol { part; _ } ->
      part
  | Switch _ | Works _ | Telephone _ | Crossing _ | Hollow _ | Mine | Fence _
  | Ladder _ | Relay _ | Cell _ | Panel ->
      None

(* How long a picture of one takes to open is not read from it: a guess. *)
let takes = function
  | Barrier _ | Gate { slides = true; _ } | Lock _ | Panel -> 20
  | Ladder _ -> 25
  | Gate { slides = false; _ } -> 40
  | Bridge { out; down; speed; _ } ->
      let far = Float.hypot (down.x -. out.x) (down.y -. out.y) in
      Int.max 1 (Float.to_int (Float.ceil (far /. Float.max 0.1 speed)))
  | Petrol _ | Switch _ | Works _ | Telephone _ | Crossing _ | Hollow _ | Mine
  | Fence _ | Relay _ | Cell _ ->
      0
