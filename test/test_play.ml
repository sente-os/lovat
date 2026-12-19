module Place = Formats.Place
module Walk = Play.Walk

let place x y = { Place.x; y; z = 0. }
let stop ?(wait = 0.) ?angle at = { Walk.at; wait; angle }

let where what (x, y) walk =
  let at = Walk.at walk in
  Alcotest.(check (pair (float 0.001) (float 0.001))) what (x, y) (at.x, at.y)

let corners = [ stop (place 0. 0.); stop (place 10. 0.); stop (place 10. 10.) ]

let along ?(speed = 2.) stops ending =
  Walk.along stops ending ~speed ~from:(place 0. 0.) ~angle:30.

let test_round () =
  let walk = along corners Round in
  where "on the first side" (6., 0.) (Walk.after 3. walk);
  where "round the corner" (10., 4.) (Walk.after 7. walk);
  Alcotest.(check (float 0.001))
    "facing down" 90.
    (Walk.angle (Walk.after 7. walk));
  Alcotest.(check (float 0.001))
    "as far as it went" 14.
    (Walk.walked (Walk.after 7. walk));
  where "and round again" (6., 0.)
    (Walk.after (3. +. ((20. +. sqrt 200.) /. 2.)) walk)

let test_small_steps () =
  let rec steps n walk =
    if n = 0 then walk else steps (n - 1) (Walk.after 0.1 walk)
  in
  where "the same in many steps as in one" (10., 4.)
    (steps 70 (along corners Round))

let test_back () =
  let walk = along corners Back in
  where "back from the last" (10., 8.) (Walk.after 11. walk);
  where "and from the first" (2., 0.) (Walk.after 21. walk)

let test_waits () =
  let stops =
    [ stop (place 0. 0.); stop ~wait:5. ~angle:180. (place 10. 0.) ]
  in
  let there = Walk.after 8. (along stops Back) in
  where "waits" (10., 0.) there;
  Alcotest.(check bool) "standing" false (Walk.moving there);
  Alcotest.(check (float 0.)) "as it is told to face" 180. (Walk.angle there);
  where "then goes on" (8., 0.) (Walk.after 3. there)

let test_stays () =
  let walk = Walk.after 100. (along corners Stay) in
  where "at the last" (10., 10.) walk;
  Alcotest.(check bool) "standing" false (Walk.moving walk)

(* Each of these would go on for ever if it were walked. *)
let test_nowhere () =
  List.iter
    (fun walk ->
      where "where it was" (0., 0.) (Walk.after 10. walk);
      Alcotest.(check (float 0.)) "as it faced" 30. (Walk.angle walk))
    [
      along [] Round;
      along [ stop (place 0. 0.) ] Round;
      along [ stop (place 0. 0.); stop (place 0. 0.) ] Back;
      along ~speed:0. corners Round;
    ]

let mission =
  {|.FASE0000 [
  .PATRULLAS [ [
    .NSOLDIERS 2 .XYZ [ 100 0 0 ] .ANGULO 0
    .RUTADEF [ [ .TIPORUTA LOOP .VEL [ ]
      .RUTA [ [ .XYZ [ 100 0 0 ] ] [ .XYZ [ 200 0 0 ] ] ] ] ]
    .ANIMCABO HEAD .ANIMSOLDADO TAIL ] ]
  .ELEMENTOS [
    [ .CLASS BICHOALIADO .XYZ [ 1 2 3 ] .ANGULO 135 .GRAPH [ .ANIM HERO ]
      .ELEMENTOS [ [ .CLASS MACRO .MACRO TOY ] ] ]
    [ .CLASS MACRO .MACRO GUARD .XYZ [ 5 0 0 ] .Angulo 30 .Grafico OTHER
      .AcPatrulla [ acPatrulla [ .PATRULLA [ [ .VEL 1 .TIPORUTA PINGPONG
        .RUTA [ [ .XYZ [ 5 0 0 ] ] [ .XYZ [ 25 0 0 ] ] ] ] ] ] ] ]
    [ .CLASS MACRO .MACRO NEST .XYZ [ 7 0 0 ] .Angulo 45 ]
    [ .CLASS MACRO .MACRO TESTIGO .XYZ [ 0 0 0 ] ]
    [ .CLASS MACRO .MACRO GUARD ] ]
]|}

let macro = function
  | "GUARD" ->
      Some
        {|.CLASS BICHO .VARIABLES [ CAngulo.0 GGrafico.PLAIN AAcPatrulla ]
.ANGULO $Angulo .GRAPH [ .ANIM $Grafico ] .ACCIONES [ [ $AcPatrulla [ ] ] ]|}
  | "NEST" ->
      Some
        {|.VARIABLES [ GGrafico.GUNNER ] .GRAPH [ .ANIM GUN ]
.ELEMENTOS [ [ .CLASS BICHO .GRAPH [ .ANIM $Grafico ] ] ]|}
  | _ -> None

let test_mission () =
  match Play.Mission.of_string ~macro mission with
  | Error error -> Alcotest.fail (Play.Mission.error_to_string error)
  | Ok ones ->
      Alcotest.(check (list (pair string bool)))
        "who is in it"
        [
          ("HEAD", false);
          ("TAIL", false);
          ("HERO", true);
          ("OTHER", false);
          ("GUN", false);
          ("GUNNER", false);
        ]
        (List.map
           (fun (one : Play.Mission.one) -> (one.animation, one.ours))
           ones);
      let after ticks =
        List.map
          (fun (one : Play.Mission.one) ->
            (Walk.at (Walk.after ticks one.walk)).x)
          ones
      in
      Alcotest.(check (list (float 0.001)))
        "where they begin"
        [ 100.; 70.; 1.; 5.; 7.; 7. ]
        (after 0.);
      Alcotest.(check (list (float 0.001)))
        "and where they go"
        [ 120.; 90.; 1.; 15.; 7.; 7. ]
        (after 10.);
      Alcotest.(check (list (float 0.)))
        "the way they face"
        [ 0.; 0.; 135.; 30.; 45.; 45. ]
        (List.map (fun (one : Play.Mission.one) -> Walk.angle one.walk) ones)

let test_bad_mission () =
  (match Play.Mission.of_string ~macro:(fun _ -> None) mission with
  | Error (No_macro name) -> Alcotest.(check string) "its name" "GUARD" name
  | Error (Bad_script _ | Not_a_mission) | Ok _ ->
      Alcotest.fail "a missing macro was passed over");
  match Play.Mission.of_string ~macro "" with
  | Error Not_a_mission -> ()
  | Error (Bad_script _ | No_macro _) | Ok _ ->
      Alcotest.fail "an empty mission was taken"

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "play"
    [
      ( "walks",
        [
          case "round" test_round;
          case "in small steps" test_small_steps;
          case "back and forth" test_back;
          case "waits" test_waits;
          case "to the end" test_stays;
          case "nowhere to go" test_nowhere;
        ] );
      ( "missions",
        [ case "who is where" test_mission; case "damaged" test_bad_mission ] );
    ]
