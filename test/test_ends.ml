module Ground = Play.Ground
module Judge = Play.Judge
module Mission = Play.Mission
module Rules = Play.Rules
module State = Play.State

let place = Arena.place
let found = Arena.found

(* How it ended: whether it was won, and the key of the words for it. *)
let ended = Alcotest.(option (pair bool string))

let ending (t : State.t) =
  Option.map
    (fun ({ outcome; why } : State.verdict) ->
      ((match outcome with Won -> true | Lost -> false), why))
    t.verdict

let won = Some (true, "")
let lost why = Some (false, why)
let ends what expected t = Alcotest.check ended what expected (ending t)
let gone t n = State.change t n (fun body -> { body with gone = true })
let dead t n = State.change t n (fun body -> { body with dead = true })
let aboard vehicle t n = Play.Vehicles.board t n ~vehicle
let captive (one : Mission.one) = { one with captive = true }
let target name x y = Arena.one ~name Scenery x y

let mission ?escape ?point ?(number = 1) ?(objectives = []) ?(par = 3000) ones =
  State.make Arena.wide_field ~objectives
    ~mission:{ Mission.empty with number; objectives; escape; point; par; ones }
    ones

(* Two men, 0 and 1, the truck they are to leave in, 2, and a goal, 3. *)
let flight ?point ?number ?(second = Arena.marine 1500. 600.) () =
  mission ?number ~objectives:[ "GOAL" ]
    ~escape:{ Mission.vehicle = "CAMION"; point }
    [
      Arena.green_beret 1500. 500.;
      second;
      Arena.vehicle "CAMION" 500. 500.;
      target "GOAL" 3500. 2500.;
    ]

let all_aboard t = List.fold_left (aboard 2) t [ 0; 1 ]

(* {1 Lost} *)

let test_one_dead () =
  ends "at once, when one of two dies" (lost "AMUC")
    (Judge.on (dead (flight ()) 1))

let test_all_dead () =
  let t = List.fold_left dead (flight ()) [ 0; 1 ] in
  ends "not at once, when nobody is left" None (Arena.ticks 100 Judge.on t);
  ends "but 100 ticks later" (lost "ALMU") (Arena.ticks 101 Judge.on t)

let test_all_captive () =
  let t =
    mission ~objectives:[ "GOAL" ]
      [ captive (Arena.green_beret 500. 500.); target "GOAL" 3500. 2500. ]
  in
  ends "as when nobody is free" (lost "ALMU") (Arena.ticks 101 Judge.on t)

let test_no_vehicle () =
  let t = dead (flight ()) 2 in
  ends "not at once, without a way out" None (Arena.ticks 100 Judge.on t);
  ends "but 100 ticks later" (lost "NOES") (Arena.ticks 101 Judge.on t)

let test_left_behind () =
  let t = flight ~second:(captive (Arena.marine 1500. 600.)) () in
  let t = aboard 2 (gone t 3) 0 in
  ends "one who is not free is left behind" (lost "ALOL")
    (Arena.ticks 2 Judge.on t)

let test_final () =
  let t = Judge.on (dead (flight ()) 1) in
  let t = List.fold_left gone t [ 0; 2; 3 ] in
  ends "it stays as it ended" (lost "AMUC") (Arena.ticks 200 Judge.on t)

(* {1 Won} *)

let test_escape () =
  let t = flight () in
  ends "the goal is gone, and nobody in the truck" None (Judge.on (gone t 3));
  ends "only one is in it" None (Judge.on (aboard 2 (gone t 3) 0));
  ends "all are, and the goal stands" None
    (Arena.ticks 200 Judge.on (all_aboard t));
  ends "all are, and it is gone" won (Judge.on (all_aboard (gone t 3)))

let test_point () =
  let at point = Judge.on (all_aboard (gone (flight ~point ()) 3)) in
  ends "not where they are to go" None (at (2500., 500.));
  ends "there" won (at (400., 400.))

let test_no_goal () =
  ends "with nothing to do it goes on" None
    (Arena.ticks 200 Judge.on (mission [ Arena.green_beret 500. 500. ]));
  let t = mission ~objectives:[ "NOBODY" ] [ Arena.green_beret 500. 500. ] in
  ends "a goal that is not there is never reached" None
    (Arena.ticks 200 Judge.on t)

let test_namesakes () =
  let t =
    mission ~objectives:[ "PATROL" ]
      [
        Arena.green_beret 500. 500.;
        target "PATROL" 2500. 500.;
        target "PATROL" 2600. 500.;
      ]
  in
  ends "one of two" None (Judge.on (gone t 1));
  ends "both" won (Judge.on (gone (gone t 1) 2))

(* In the first mission, and in the one with the rockets, the explosion has to
   be over. *)
let test_waits_out () =
  let burning number =
    let t =
      mission ~number ~objectives:[ "RADIO" ]
        [ Arena.green_beret 500. 500.; Arena.station 2500. 500. ]
    in
    State.change t 1 (fun body -> { body with burns = Some 3 })
  in
  List.iter
    (fun (number, expected) ->
      ends
        (Printf.sprintf "mission %d, while the goal burns" number)
        expected
        (Judge.on (burning number)))
    [ (0, None); (1, won); (17, None); (18, won) ]

(* How long the vehicle is watched as it leaves, for each mission that has a way
   off of its own. *)
let test_way_off () =
  let leaves number = Judge.on (all_aboard (gone (flight ~number ()) 3)) in
  List.iter
    (fun (number, event, ticks) ->
      let t = leaves number in
      let what text = Printf.sprintf "mission %d %s" number text in
      Alcotest.(check bool)
        (what "has them driven off")
        true (Option.is_some t.leaving);
      Alcotest.(check (list string))
        (what "tells the vehicle") [ event ] (Arena.sent t);
      ends (what "is not over yet") None (Arena.ticks (ticks - 1) Judge.on t);
      ends (what "is won") won (Arena.ticks ticks Judge.on t))
    [
      (2, "DEMO", 300);
      (3, "HCAM", 100);
      (4, "DEMO", 200);
      (6, "DEMO", 200);
      (7, "DEMO", 150);
      (8, "DEMO", 150);
      (9, "DEMO", 70);
      (10, "DEMO", 180);
      (12, "DEMO", 100);
      (13, "DEMO", 100);
    ];
  List.iter
    (fun number ->
      ends (Printf.sprintf "mission %d ends there" number) won (leaves number))
    [ 1; 5; 11; 15; 16; 17; 18; 19; 20 ]

let test_training () =
  let train ~at =
    mission ~number:21 ~objectives:[ "GOAL" ] ~point:(2500., 500.)
      [
        Arena.green_beret at 500.;
        Arena.marine 500. 500.;
        target "GOAL" 3500. 2500.;
      ]
  in
  ends "the first man there, and the goal stands" None
    (Judge.on (train ~at:2400.));
  ends "the goal is gone, and he is not there" None
    (Judge.on (gone (train ~at:500.) 2));
  ends "both" won (Judge.on (gone (train ~at:2400.) 2));
  ends "another's death does not end it" None
    (Arena.ticks 200 Judge.on (dead (train ~at:500.) 1))

(* {1 The mark} *)

let test_merit () =
  let mark ~clock ~harmed =
    let t = mission ~par:1000 [ Arena.green_beret 0. 0.; Arena.marine 0. 0. ] in
    Judge.merit { t with clock; harmed }
  in
  List.iter
    (fun (clock, harmed, expected) ->
      Alcotest.(check int)
        (Printf.sprintf "%d ticks of 1000, %d of harm to two" clock harmed)
        expected (mark ~clock ~harmed))
    [
      (0, 0, 3);
      (1499, 99, 3);
      (1500, 0, 2);
      (2499, 0, 2);
      (2500, 0, 2);
      (3500, 0, 1);
      (0, 100, 2);
      (0, 200, 2);
      (0, 300, 1);
      (2500, 200, 1);
      (3500, 200, 0);
      (3500, 300, 0);
    ]

(* {1 What happens in one mission alone} *)

let special number ones = mission ~number ones
let event name = State.Event { name; to_ = None }

let on_ground (t : State.t) (x, y) =
  Option.is_some (Ground.stands t.ground (place x y) ~step:35.)

(* Whoever is on a bridge dies with it, and nobody walks there again. *)
let test_collapses () =
  List.iter
    (fun (number, news, (x, y)) ->
      let t =
        Rules.heard
          (special number [ Arena.soldier x y; Arena.soldier 5. 5. ])
          news
      in
      let what text =
        Printf.sprintf "mission %d, %.0f,%.0f %s" number x y text
      in
      Alcotest.(check bool)
        (what "can't be walked on")
        false
        (on_ground t (x, y));
      Alcotest.(check bool) (what "kills who is there") true (found t 0).dead;
      Alcotest.(check bool) (what "and nobody else") false (found t 1).dead)
    ([
       (2, State.Blown "ARCO", (2110., 1081.));
       (8, Blown "CASA03A", (682., 1323.));
       (9, Blown "TECHO", (1930., 1155.));
       (15, Blown "TUNEL", (1250., 600.));
     ]
    @ List.concat_map
        (fun number ->
          [
            (number, State.Blown "BOQUETE_PUENTE", (1202., 1717.));
            (number, Blown "BOQUETE1_PUENTE", (1468., 1926.));
            (number, Blown "BOQUETE2_PUENTE", (1748., 2193.));
          ])
        [ 10; 11 ]
    @ List.mapi
        (fun n at -> (17, event (Printf.sprintf "PRT%d" (n + 1)), at))
        [
          (1344., 1176.);
          (1400., 1191.);
          (1453., 1215.);
          (1500., 1233.);
          (1550., 1250.);
          (1615., 1275.);
          (1663., 1289.);
          (1715., 1308.);
        ])

let test_opens () =
  List.iter
    (fun (news, (x, y)) ->
      let t = special 20 [] in
      let shut =
        { t with ground = Ground.opened t.ground (place x y) ~open_:false }
      in
      Alcotest.(check (pair bool bool))
        "a way opens where a rocket stood" (false, true)
        (on_ground shut (x, y), on_ground (Rules.heard shut news) (x, y)))
    [ (State.Gone "V2_A", (2073., 1113.)); (Gone "V2_B", (2091., 1481.)) ]

(* A canvas that stops a look, until it has burnt. *)
let test_canvas () =
  let canvas =
    Arena.ground ~side:1000
      (List.init 12 (fun n -> if n = 2 then ("0 0 0", 0, 16) else Arena.field))
  in
  let t =
    State.make canvas ~objectives:[]
      ~mission:{ Mission.empty with number = 2 }
      []
  in
  let sees (t : State.t) =
    Ground.clear t.ground ~from:(place 1900. 500.) (place 3100. 500.)
  in
  Alcotest.(check (pair bool bool))
    "it can be looked through then" (false, true)
    (sees t, sees (Rules.heard t (Blown "LONA1")))

let sends what expected t =
  Alcotest.(check (list string)) what expected (Arena.sent t)

let test_passed_on () =
  let hears number ones news = Rules.heard (special number ones) news in
  sends "the second patrol goes on its round" [ "RRU2" ]
    (hears 15 [] (event "CRP2"));
  sends "a tank taken" [ "TROB" ] (hears 4 [] (Boarded "TANQUE_AL"));
  sends "a tank destroyed" [ "EXPL" ] (hears 4 [] (Blown "TANQUE_2"));
  sends "the gun gone" [ "COME" ] (hears 7 [] (Gone "EXPL_LEOP1"));
  sends "the sleepers are up" [ "PBC1" ] (hears 5 [] (event "RALA"));
  let taken = hears 4 [] (Boarded "TANQUE_AL") in
  sends "and only once" [ "TROB" ] (Rules.heard taken (Boarded "TANQUE_AL"));
  sends "nothing in another mission" [] (hears 1 [] (event "CRP2"))

let test_calls_the_truck () =
  let t number =
    mission ~number ~objectives:[ "ONE"; "TWO" ]
      [ target "ONE" 500. 500.; target "TWO" 600. 500. ]
  in
  let comes t = Arena.sent (Rules.watch t) in
  List.iter
    (fun (number, after_one) ->
      let what = Printf.sprintf "mission %d, %s" number in
      let t = t number in
      Alcotest.(check (list string)) (what "nothing gone") [] (comes t);
      Alcotest.(check (list string)) (what "one") after_one (comes (gone t 0));
      Alcotest.(check (list string))
        (what "both") [ "COME" ]
        (comes (gone (gone t 0) 1)))
    [ (8, [ "COME" ]); (9, [ "COME" ]); (11, []) ]

(* {2 The dam of mission 3} *)

let fire name x y =
  Arena.one ~name
    (Station
       {
         shape = Ring 2.;
         radius = 0.;
         damage = 0;
         lasts = 20;
         ruin = [];
         falls_to = [];
         blast = By_house;
         sends = None;
         after = None;
         relays = None;
       })
    x y

let test_dam () =
  let t =
    special 3
      [
        fire "FUEGOPRESA1" 500. 500.;
        fire "FUEGOPRESA2" 1500. 500.;
        fire "FUEGOPRESA3" 2500. 500.;
        fire "FUEGOPRESA4" 3500. 500.;
        target "PUNTOEXPLOPRESA1" 600. 600.;
        target "PUNTOEXPLOPRESA3" 2600. 600.;
      ]
  in
  let blown = Rules.heard t (Blown "PUNTOEXPLOPRESA3") in
  let burning t =
    List.filter (fun n -> (found t n).State.fuse) [ 0; 1; 2; 3 ]
  in
  Alcotest.(check (list int)) "the nearest fire starts" [ 2 ] (burning blown);
  Alcotest.(check (float 0.1))
    "where the dam broke" 0.
    (State.distance (State.place (found blown 2)) (place 2600. 600.));
  Alcotest.(check (list int))
    "and no other, when it is hit again" [ 2 ]
    (burning (Rules.heard blown (Blown "PUNTOEXPLOPRESA1")));
  sends "the truck comes once the fire is out" [ "CAMA" ]
    (Rules.heard blown (Gone "FUEGOPRESA3"))

(* As one that a bomb sets off does, so that it is over some time. *)
let test_burns () =
  let t = special 3 [ fire "FUEGOPRESA1" 500. 500. ] in
  let t = Play.Harm.explode t 0 (found t 0) in
  Alcotest.(check (option int)) "it burns" (Some 0) (found t 0).burns

(* The dam's fires are not solid and say they feel no explosion; a submarine
   says so too, but is solid. *)
let test_feels_blasts () =
  let falls fields =
    let script =
      Printf.sprintf
        {|.FASE0000 [ .PATRULLAS [ ] .ELEMENTOS [ [ .CLASS BICHO .TOKEN A
          .XYZ [ 1 2 0 ] .VOLCOLISION [ CILINDRO [ .H 2 .R 2 ] ] %s
          .ACCIONES [ [ acExplotaCasa [ .TIEMPO 20 ] ] ] ] ] ]|}
        fields
    in
    match Mission.of_string ~macro:(fun _ -> None) script with
    | Ok { ones = [ { role = Station { falls_to; _ }; _ } ]; _ } ->
        not (List.is_empty falls_to)
    | Ok _ -> Alcotest.fail "it is no building"
    | Error error -> Alcotest.fail (Mission.error_to_string error)
  in
  List.iter
    (fun (fields, expected) ->
      Alcotest.(check bool) ("a bomb, with " ^ fields) expected (falls fields))
    [
      ("", true);
      (".DETECTAEXPLOSION 1 .LISTAS [ ]", true);
      (".DETECTAEXPLOSION 0 .LISTAS CHOC", true);
      (".DETECTAEXPLOSION 0 .LISTAS [ EJEC CHOC ]", true);
      (".DETECTAEXPLOSION 0 .LISTAS [ ]", false);
      (".DETECTAEXPLOSION 0 .LISTAS EJEC", false);
    ]

let line called =
  {
    State.line =
      {
        Mission.at = (500., 500.);
        called;
        whom = [];
        event = "ELEC";
        one_way = false;
        its_own = true;
      };
    ends = None;
    armed = true;
  }

let armed (t : State.t) =
  List.filter_map
    (fun (trip : State.trip) ->
      if trip.armed then Some trip.line.called else None)
    t.trips

let test_lines () =
  let with_lines number names =
    { (special number []) with trips = List.map line names }
  in
  let t = with_lines 3 [ "TRP1"; "TRP2"; "TRP3"; "OTHER" ] in
  let off = Rules.heard t (event "DEAL") in
  Alcotest.(check (list string)) "without current" [ "OTHER" ] (armed off);
  Alcotest.(check int)
    "and with it again" 4
    (List.length (armed (Rules.heard off (event "ACAL"))));
  Alcotest.(check int)
    "as often as the switch is thrown" 1
    (List.length
       (armed (Rules.heard (Rules.heard off (event "ACAL")) (event "DEAL"))));
  let t = Rules.heard (with_lines 12 [ "BURN"; "JAIL" ]) (event "START") in
  Alcotest.(check (list string)) "no fire at first" [ "JAIL" ] (armed t);
  Alcotest.(check (list string))
    "then there is" [ "BURN"; "JAIL" ]
    (armed (Rules.heard t (event "BURN")))

let test_freed () =
  let t =
    special 4
      [
        captive (Arena.one ~name:"PILOTO" Commando 500. 500.);
        captive (Arena.green_beret 600. 500.);
      ]
  in
  List.iter
    (fun news ->
      let t = Rules.heard t news in
      Alcotest.(check (pair bool bool))
        "the pilot is free, and nobody else" (false, true)
        ((found t 0).captive, (found t 1).captive))
    [ event "FUGA"; Blown "PUERTAALAMBRADA" ]

let test_hidden () =
  let t = special 5 [ target "TANQUE" 500. 500.; target "BARRIL" 600. 500. ] in
  let there t = List.map (fun n -> State.there (found t n)) [ 0; 1 ] in
  let began = Rules.heard t (event "START") in
  Alcotest.(check (list bool)) "in its hangar" [ false; true ] (there began);
  Alcotest.(check (list bool))
    "out of it" [ true; true ]
    (there (Rules.heard began (event "RALA")))

let test_bridge_lost () =
  let t =
    special 10 [ Arena.green_beret 500. 500.; target "BOQUETE1_PUENTE" 9. 9. ]
  in
  Alcotest.(check bool)
    "its switch sets a charge off" true
    (found (Rules.heard t (event "INT2")) 1).fuse;
  ends "the engineers blew the bridge" (lost "BOOM")
    (Arena.ticks 2 Judge.on (Rules.heard t (Blown "BOQUETE1_PUENTE")));
  let ours = special 11 [ Arena.green_beret 500. 500. ] in
  ends "which is the goal in the next mission" None
    (Arena.ticks 200 Judge.on (Rules.heard ours (Blown "BOQUETE1_PUENTE")))

let test_general_gone () =
  let t = special 16 [ Arena.green_beret 500. 500. ] in
  ends "the general has got away" (lost "HUGE")
    (Arena.ticks 2 Judge.on (Rules.heard t (event "HUGE")))

(* {2 The belt of mission 17} *)

let test_belt () =
  let belt = Arena.ground ~side:1000 (List.init 12 (fun _ -> Arena.field)) in
  let t =
    State.make belt ~objectives:[]
      ~mission:{ Mission.empty with number = 17 }
      [ Arena.soldier 2115. 1665. ]
  in
  (* All three of its stretches are in one part of this ground, so he goes by
     the sum of their ways. *)
  let x t = (State.place (found t 0)).x in
  let runs = Arena.ticks 40 Rules.run_belt { t with belt_aim = 1. } in
  Alcotest.check Arena.near "its speed grows by a twentieth a tick" 1. runs.belt;
  Alcotest.(check bool) "it carries him on" true (x runs > 2115.);
  let back = Arena.ticks 200 Rules.run_belt (Rules.heard runs (event "I1ON")) in
  Alcotest.check Arena.near "a switch turns it round" (-3.) back.belt;
  Alcotest.(check bool) "and him with it" true (x back < x runs);
  Alcotest.check Arena.near "and the other way again" 1.
    (Arena.ticks 200 Rules.run_belt (Rules.heard back (event "I1OF"))).belt;
  Alcotest.check Arena.near "there is none elsewhere" 2115.
    (x
       (Arena.ticks 40 Rules.run_belt
          { t with belt_aim = 1.; mission = { t.mission with number = 16 } }))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "the end of a mission"
    [
      ( "lost",
        [
          case "one dead" test_one_dead;
          case "all dead" test_all_dead;
          case "all captive" test_all_captive;
          case "no vehicle" test_no_vehicle;
          case "left behind" test_left_behind;
          case "for good" test_final;
        ] );
      ( "won",
        [
          case "in the vehicle" test_escape;
          case "at its point" test_point;
          case "without a goal" test_no_goal;
          case "all of one name" test_namesakes;
          case "once it has burnt out" test_waits_out;
          case "driven off" test_way_off;
          case "in training" test_training;
        ] );
      ("the mark", [ case "time and harm" test_merit ]);
      ( "one mission alone",
        [
          case "what collapses" test_collapses;
          case "what opens" test_opens;
          case "canvas" test_canvas;
          case "passed on" test_passed_on;
          case "the truck comes" test_calls_the_truck;
          case "the dam" test_dam;
          case "set off by the mission" test_burns;
          case "what no bomb sets off" test_feels_blasts;
          case "lines" test_lines;
          case "the pilot" test_freed;
          case "the hangar" test_hidden;
          case "the bridge" test_bridge_lost;
          case "the general" test_general_gone;
          case "the belt" test_belt;
        ] );
    ]
