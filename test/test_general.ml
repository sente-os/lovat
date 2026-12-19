module General = Play.General
module Mission = Play.Mission
module State = Play.State
module Walk = Play.Walk

let place = Arena.place
let found = Arena.found

let way called =
  {
    Play.Route.called;
    stops = [ Walk.stop (place 3000. 2000.) ];
    ending = Stay;
    speed = 2.;
  }

let ways = [ "CHUI"; "HGDE"; "BCKH"; "C1C2"; "C2C1"; "HUDE"; "TTC1"; "TTC2" ]

(* He is 0, his headquarters 1, his cars 2 and 3, the tram 4,
   and what the headquarters is in, which can be blown up, 5. *)
let t =
  let general =
    Arena.one ~name:"GENERAL"
      (Soldier
         {
           temper = Nervous 50;
           leaves = false;
           weapon = Nothing;
           patrol = None;
         })
      1000. 1000.
  in
  let tram =
    let line = [ Walk.stop (place 3000. 100.) ] in
    {
      (Arena.vehicle ~drive:(Railed { gains = 0.25 }) "TRANVIA" 100. 100.) with
      walk = Walk.along line Stay ~speed:5. ~from:(place 100. 100.) ~angle:0.;
    }
  in
  State.make Arena.wide_field ~objectives:[]
    ~mission:{ Mission.empty with number = 16 }
    [
      { general with duty = { general.duty with ways = List.map way ways } };
      Arena.one ~name:"COMANDANCIA"
        (House
           {
             hides = false;
             jail = false;
             reserve = 0;
             building = Some "CASA01A";
             box = (0, 0, 0, 0);
           })
        1500. 1200.;
      Arena.vehicle "COCHE" 1506. 1513.;
      Arena.vehicle "COCHE2" 785. 1333.;
      tram;
      { (Arena.station 1493. 1239.) with name = "CASA01A" };
    ]

let without n t = State.change t n (fun body -> { body with gone = true })
let burning n t = State.change t n (fun body -> { body with burns = Some 3 })
let after events t = List.fold_left General.hear t events

let on_his_way what expected t =
  Alcotest.(check string) what expected (found t 0).way

let is_inside (t : State.t) = Option.is_some (found t 0).indoors

let test_alarm () =
  on_his_way "he does not flee before it" "" (after [ "ANY" ] t);
  let fled = after [ "RALA" ] t in
  on_his_way "he flees" "CHUI" fled;
  on_his_way "once only" "HGDE"
    (after [ "RALA" ]
       (State.change fled 0 (fun body -> { body with way = "HGDE" })))

let test_tram () =
  let runs (t : State.t) = Option.is_some (found t 4).drives in
  Alcotest.(check (list bool))
    "it stops at its next stop after the alarm, and not before"
    [ true; true; false ]
    (List.map runs [ t; after [ "PARA" ] t; after [ "RALA"; "PARA" ] t ])

let test_headquarters () =
  let inside = after [ "RALA"; "ENGE" ] t in
  Alcotest.(check bool) "he goes in" true (is_inside inside);
  Alcotest.(check (list (pair int string)))
    "for a hundred ticks"
    [ (100, "SALE") ]
    inside.later;
  let out = after [ "SALE" ] inside in
  Alcotest.(check bool) "he comes out" false (is_inside out);
  Alcotest.check Arena.near "by its door" 0.
    (State.distance (State.place (found out 0)) (place 1577. 1225.));
  on_his_way "on the way to a car" "HGDE" out;
  List.iter
    (fun ruin ->
      let t = after [ "RALA"; "ENGE" ] (ruin 1 t) in
      Alcotest.(check bool) "not into a ruin" false (is_inside t);
      on_his_way "but past it" "CHUI" t)
    [ without; burning ]

let test_cars () =
  List.iter
    (fun (event, car, instead) ->
      let what = Printf.sprintf "%s, with the car %s" event in
      on_his_way (what "there") "" (after [ event ] t);
      List.iter
        (fun ruin ->
          on_his_way (what "destroyed") instead (after [ event ] (ruin car t)))
        [ without; burning ])
    [
      ("VC2D", 2, "BCKH");
      ("VC1D", 3, "C1C2");
      ("HAC1", 3, "TTC1");
      ("HAC2", 2, "TTC2");
    ]

let test_back () =
  let back = after [ "HVAC" ] t in
  Alcotest.(check bool) "in again" true (is_inside back);
  let out = after [ "HUDE" ] back in
  Alcotest.check Arena.near "out by another door" 0.
    (State.distance (State.place (found out 0)) (place 1104. 1418.));
  on_his_way "and on" "HUDE" out;
  on_his_way "to the first car, where there is nothing left" "C2C1"
    (after [ "HVAC" ] (without 1 t))

let test_dies () =
  let inside = after [ "ENGE" ] t in
  let blown = Play.Harm.explode inside 5 (found inside 5) in
  Alcotest.(check bool) "with his headquarters" true (found blown 0).dead;
  on_his_way "and goes nowhere then" "" (after [ "VC2D" ] (without 2 blown))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "the general of mission 16"
    [
      ( "his flight",
        [
          case "the alarm" test_alarm;
          case "the tram" test_tram;
          case "the headquarters" test_headquarters;
          case "the cars" test_cars;
          case "back again" test_back;
          case "his end" test_dies;
        ] );
    ]
