module Script = Formats.Script

type t = {
  called : string;
  stops : Walk.stop list;
  ending : Walk.ending;
  speed : float;
}

(* For one that gives none. *)
let usual_speed = 1.5

let errands items =
  let goes =
    match (Fields.name items "CONT", Fields.is_on items "CASA") with
    | Some house, true -> [ Walk.Go_in house ]
    | Some vehicle, false -> [ Walk.Board vehicle ]
    | None, (true | false) -> []
  in
  List.map (fun event -> Walk.Send event) (Fields.names items "EVENTO") @ goes

let stop items =
  Option.map
    (fun at ->
      {
        Walk.at;
        wait = Fields.number items "ESPERA" ~usual:0.;
        angle = Script.number items "ANGULO";
        speed = Script.number items "VELOCIDADTRAMO";
        does = errands items;
      })
    (Script.place items "XYZ")

let of_script items =
  {
    called = Option.value (Fields.name items "NOMBRE") ~default:"";
    stops = List.filter_map stop (Fields.lists items "RUTA");
    ending =
      (match Fields.name items "TIPORUTA" with
      | Some "PINGPONG" -> Back
      | Some "STOPPED" -> Stay
      | Some "EXIT" -> Leave
      | Some "JUMP" -> Again
      | Some _ | None -> Round);
    speed = Fields.number items "VEL" ~usual:usual_speed;
  }

let follow ?lead t ~from ~angle =
  Walk.along ?lead t.stops t.ending ~speed:t.speed ~from ~angle

let form =
  let part = Form.part in
  Form.whole
    ~usual:{ called = ""; stops = []; ending = Stay; speed = usual_speed }
    [
      part "called" Form.word
        (fun t -> t.called)
        (fun called t -> { t with called });
      part "stops" (Form.list Walk.stop_form)
        (fun t -> t.stops)
        (fun stops t -> { t with stops });
      part "ending" Walk.ending_form
        (fun t -> t.ending)
        (fun ending t -> { t with ending });
      part "speed" Form.float
        (fun t -> t.speed)
        (fun speed t -> { t with speed });
    ]
