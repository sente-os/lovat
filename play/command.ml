type deed =
  | Take of string option
  | Lie_down
  | Stand_up
  | Use of { on : int; run : bool }
  | Throw of Formats.Place.t
  | Collect of { from : int; run : bool }
  | Embark of { vehicle : int; run : bool }
  | Enter of { house : int; run : bool }
  | Work of { on : int; run : bool }
  | Climb of { walls : Ground.wall list; run : bool }
  | Fire of Formats.Place.t

type t =
  | Go of {
      who : int list;
      run : bool;
      water : Formats.Place.t option;
      places : Formats.Place.t list;
    }
  | Does of { who : int; deed : deed }

let who = function Go { who; _ } -> who | Does { who; _ } -> [ who ]

let carry_out world = function
  | Go { who; run; water; places } -> World.go world who ~run ?water places
  | Does { who; deed } -> (
      match deed with
      | Take thing -> World.take world who thing
      | Lie_down -> World.lie_down world who
      | Stand_up -> World.stand_up world who
      | Use { on; run } -> World.use world who ~on ~run
      | Throw at -> World.throw world who ~at
      | Collect { from; run } -> World.collect world who ~from ~run
      | Embark { vehicle; run } -> World.embark world who ~vehicle ~run
      | Enter { house; run } -> World.enter world who ~house ~run
      | Work { on; run } -> World.work world who ~on ~run
      | Climb { walls; run } -> World.climb world who walls ~run
      | Fire at -> World.fire world who ~at)

let thing = Form.option Form.word
let whom = Form.pair Form.int Form.bool
let people = Form.list Form.int
let places = Form.list Form.place
let water = Form.option Form.place
let walls = Form.list (Form.pair Form.place Form.place)

let write_deed = function
  | Take kind -> [ Form.Word "take"; thing.write kind ]
  | Lie_down -> [ Word "lie-down" ]
  | Stand_up -> [ Word "stand-up" ]
  | Use { on; run } -> [ Word "use"; whom.write (on, run) ]
  | Throw at -> [ Word "throw"; Form.place.write at ]
  | Collect { from; run } -> [ Word "collect"; whom.write (from, run) ]
  | Embark { vehicle; run } -> [ Word "embark"; whom.write (vehicle, run) ]
  | Enter { house; run } -> [ Word "enter"; whom.write (house, run) ]
  | Work { on; run } -> [ Word "work"; whom.write (on, run) ]
  | Climb { walls = those; run } ->
      let ends ({ foot; top } : Ground.wall) = (foot, top) in
      [ Word "climb"; walls.write (List.map ends those); Form.bool.write run ]
  | Fire at -> [ Word "fire"; Form.place.write at ]

let read_deed parts =
  let on value deed =
    Option.map (fun (on, run) -> deed on run) (whom.read value)
  in
  match parts with
  | [ Form.Word "take"; kind ] ->
      Option.map (fun kind -> Take kind) (thing.read kind)
  | [ Word "lie-down" ] -> Some Lie_down
  | [ Word "stand-up" ] -> Some Stand_up
  | [ Word "use"; it ] -> on it (fun on run -> Use { on; run })
  | [ Word "throw"; at ] -> Option.map (fun at -> Throw at) (Form.place.read at)
  | [ Word "collect"; it ] -> on it (fun from run -> Collect { from; run })
  | [ Word "embark"; it ] -> on it (fun vehicle run -> Embark { vehicle; run })
  | [ Word "enter"; it ] -> on it (fun house run -> Enter { house; run })
  | [ Word "work"; it ] -> on it (fun on run -> Work { on; run })
  | [ Word "climb"; those; run ] ->
      let ( let* ) = Option.bind in
      let* ends = walls.read those in
      let* run = Form.bool.read run in
      let wall (foot, top) = { Ground.foot; top } in
      Some (Climb { walls = List.map wall ends; run })
  | [ Word "fire"; at ] -> Option.map (fun at -> Fire at) (Form.place.read at)
  | _ -> None

let form =
  let ( let* ) = Option.bind in
  {
    Form.write =
      (function
      | Go { who; run; water = there; places = to_ } ->
          Form.List
            [
              Word "go";
              people.write who;
              Form.bool.write run;
              water.write there;
              places.write to_;
            ]
      | Does { who; deed } -> List (Form.int.write who :: write_deed deed));
    read =
      (function
      | List [ Word "go"; who; run; there; to_ ] ->
          let* who = people.read who in
          let* run = Form.bool.read run in
          let* there = water.read there in
          let* to_ = places.read to_ in
          Some (Go { who; run; water = there; places = to_ })
      | List (who :: deed) ->
          let* who = Form.int.read who in
          let* deed = read_deed deed in
          Some (Does { who; deed })
      | List [] | Word _ -> None);
  }
