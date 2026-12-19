module Rails = Play.Rails
module State = Play.State
module Walk = Play.Walk

let place = Arena.place
let found = Arena.found
let at t n = State.place (found t n)
let make ones = State.make Arena.wide_field ~objectives:[] ones

let tick n (t : State.t) =
  let t = { t with clock = t.clock + 1 } in
  Rails.on t n (found t n)

(* On a line across the field, and 0. *)
let train ?(speed = 10.) ?(crushes = 2000) () =
  let line = [ Walk.stop (place 3900. 1500.) ] in
  {
    (Arena.vehicle
       ~drive:(Railed { gains = 0.25 })
       ~needs:None ~crushes "TREN" 100. 1500.)
    with
    walk = Walk.along line Stay ~speed ~from:(place 100. 1500.) ~angle:0.;
  }

let sounds (t : State.t) sound =
  List.length
    (List.filter (fun (cue : State.cue) -> String.equal cue.sound sound) t.cues)

let test_gains () =
  let t = make [ train () ] in
  let pace n = (found (Arena.ticks n (tick 0) t) 0).pace in
  Alcotest.check Arena.near "a quarter a tick" 2.5 (pace 10);
  Alcotest.check Arena.near "up to its speed" 10. (pace 100);
  let t = Arena.ticks 10 (tick 0) t in
  Alcotest.check Arena.near "it is where that took it" 113.75 (at t 0).x

let test_whistles () =
  let heard n = sounds (Arena.ticks n (tick 0) (make [ train () ])) "BOCINA" in
  Alcotest.(check (list int))
    "once, as it passes 9" [ 0; 1; 1 ]
    (List.map heard [ 35; 38; 100 ])

let test_harms () =
  let hit ~speed =
    let t = make [ train ~speed (); Arena.barrel 150. 1500. ] in
    let t = State.change t 0 (fun body -> { body with pace = speed }) in
    let t =
      {
        t with
        bodies =
          State.People.add 1 (State.body_of (Arena.marine 150. 1500.)) t.bodies;
      }
    in
    (found (Arena.ticks 60 (tick 0) t) 1).dead
  in
  Alcotest.(check (list bool))
    "whoever it touches, unless it is slow"
    [ false; false; true; true ]
    (List.map (fun speed -> hit ~speed) [ 2.; 3.4; 3.5; 10. ])

let test_warns () =
  let t =
    make [ train (); Arena.soldier 350. 1510.; Arena.soldier 350. 1700. ]
  in
  let warned = Arena.ticks 10 (tick 0) t in
  let goes t n =
    let walk = (found t n).man.walk in
    at
      (State.change t n (fun body ->
           { body with man = { body.man with walk = Walk.after 30. walk } }))
      n
  in
  Alcotest.(check (float 1.))
    "he who is on the line is off it, on his own side" 1550. (goes warned 1).y;
  Alcotest.(check (float 1.)) "he who is not stays" 1700. (goes warned 2).y;
  let slow =
    Arena.ticks 60 (tick 0)
      (make [ train ~speed:0.9 (); Arena.soldier 350. 1510. ])
  in
  Alcotest.(check (float 1.)) "nor is one slow" 1510. (goes slow 1).y

let sleeper = Arena.device (Hollow { sends = None; change = None })

let test_broken_track () =
  let t = make [ train (); sleeper 1200. 1500. ] in
  let runs = Arena.ticks 60 (tick 0) t in
  Alcotest.(check bool)
    "it runs over a whole one" true
    ((at (Arena.ticks 200 (tick 0) t) 0).x > 1300.);
  let broken = State.change runs 1 (fun body -> { body with on = true }) in
  let stood = Arena.ticks 200 (tick 0) broken in
  Alcotest.(check bool)
    "it stops before one that is broken" true ((at stood 0).x < 1200.);
  Alcotest.(check int) "with a screech" 1 (sounds stood "TRENFREN");
  let mended = State.change stood 1 (fun body -> { body with on = false }) in
  Alcotest.check Arena.near "for good" (at stood 0).x
    (at (Arena.ticks 50 (tick 0) mended) 0).x

(* {1 What it draws} *)

let test_wagon () =
  let wagon =
    Arena.one ~name:"VAGON"
      (Wagon { behind = "TREN"; by = -120.; damage = 200 })
      0. 0.
  in
  let t = make [ train (); wagon; Arena.marine 500. 1500. ] in
  let t = Arena.ticks 5 (tick 0) t in
  let drawn = tick 1 t in
  Alcotest.check Arena.near "it is behind it" 120.
    ((at drawn 0).x -. (at drawn 1).x);
  let passes pace =
    let t =
      State.change t 0 (fun body ->
          {
            body with
            pace;
            man =
              {
                body.man with
                walk = Walk.standing (place 620. 1500.) ~angle:0.;
              };
          })
    in
    (found (tick 1 t) 2).dead
  in
  Alcotest.(check (pair bool bool))
    "and runs over whom it touches, at 3 and more" (false, true)
    (passes 2.9, passes 3.)

(* {1 A cabin on a cable} *)

let test_cabin () =
  let low = place 500. 1500. in
  let high = { (place 900. 1500.) with z = 300. } in
  let cabin =
    Arena.vehicle ~needs:None
      ~drive:(Cabin { ends = (low, high); after = 20 })
      "TELEFERICO" 500. 1500.
  in
  let t = make [ cabin; Arena.green_beret 520. 1500. ] in
  let x t = (at t 0).x in
  Alcotest.check Arena.near "it stays while nobody is in it" 500.
    (x (Arena.ticks 100 (tick 0) t));
  let aboard = Play.Vehicles.board t 1 ~vehicle:0 in
  Alcotest.check Arena.near "and 20 ticks more" 500.
    (x (Arena.ticks 21 (tick 0) aboard));
  let halfway = Arena.ticks 72 (tick 0) aboard in
  Alcotest.(check bool)
    "then it goes straight to the other end" true
    (x halfway > 500.
    && x halfway < 900.
    && Float.abs (((x halfway -. 500.) *. 0.75) -. (at halfway 0).z) < 0.01);
  let there = Arena.ticks 130 (tick 0) aboard in
  Alcotest.(check (pair (float 0.01) (float 0.01)))
    "and is there" (900., 300.)
    (x there, (at there 0).z);
  Alcotest.check Arena.near "where it waits until they get out" 900.
    (x (Arena.ticks 100 (tick 0) there));
  let out = State.change there 1 (fun body -> { body with rides = None }) in
  let again = Play.Vehicles.board (tick 0 out) 1 ~vehicle:0 in
  Alcotest.check Arena.near "and takes them back" 500.
    (x (Arena.ticks 130 (tick 0) again))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "what goes on rails"
    [
      ( "a train",
        [
          case "its speed" test_gains;
          case "its whistle" test_whistles;
          case "whom it touches" test_harms;
          case "who is in its way" test_warns;
          case "broken track" test_broken_track;
          case "its wagon" test_wagon;
        ] );
      ("a cabin", [ case "there and back" test_cabin ]);
    ]
