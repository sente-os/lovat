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

(* Squares 100 wide, four across and three down, each of the height, surface and
   flags given for its place, from the top left. *)
let ground squares =
  let point n = Printf.sprintf "%d %d" (n mod 5 * 100) (n / 5 * 100) in
  let square n (slope, surface, flags) =
    let corner = (n / 4 * 5) + (n mod 4) in
    Printf.sprintf "4 %s %d 0 0 %d\n%d\n%d\n%d\n%d\n" slope surface flags corner
      (corner + 1) (corner + 6) (corner + 5)
  in
  let text =
    String.concat "\n"
      (("20" :: List.init 20 point)
      @ (string_of_int (List.length squares) :: List.mapi square squares)
      @ [ "0"; "1"; "1 ZONE"; "0 3" ])
  in
  match Formats.Sectors.of_string text with
  | Ok sectors -> Play.Ground.of_sectors sectors
  | Error error -> Alcotest.fail (Formats.Sectors.error_to_string error)

let field = ("0 0 0", 0, 384)
let rock = ("0 0 0", 0, 260)
let roof = ("0 0 90", 0, 384)
let deep = ("0 0 0", 3, 384)

let length ~from way =
  fst
    (List.fold_left
       (fun (sum, (a : Formats.Place.t)) (b : Formats.Place.t) ->
         (sum +. Float.hypot (b.x -. a.x) (b.y -. a.y), b))
       (0., from) way)

let found = function Some way -> way | None -> Alcotest.fail "there is no way"

let test_straight () =
  let ground = ground (List.init 12 (fun _ -> field)) in
  let from = place 10. 10. in
  let way = found (Play.Ground.way ground ~from (place 390. 280.)) in
  Alcotest.(check (float 0.01))
    "no longer than a straight line" (Float.hypot 380. 270.) (length ~from way)

(* The middle of the map but for its last row cannot be walked through. *)
let test_round_it obstacle () =
  let o = obstacle in
  let ground =
    ground
      [
        field; o; o; field;
        field; o; o; field;
        field; field; field; field;
      ] [@ocamlformat "disable"]
  in
  let from = place 50. 50. in
  let way = found (Play.Ground.way ground ~from (place 350. 50.)) in
  let least = (2. *. Float.hypot 50. 150.) +. 200. in
  let length = length ~from way in
  Alcotest.(check bool)
    "round its corners, and close to them" true
    (length >= least && length < least +. 15.);
  List.iter
    (fun (at : Formats.Place.t) ->
      if at.x > 100.5 && at.x < 299.5 && at.y < 199.5 then
        Alcotest.fail "the way goes through it")
    way

(* A wall's corner cut off by half a unit, as the original's often are. *)
let test_cut_corner () =
  let text =
    "10 0 0 300 0 300 100 200 100 199.5 100 100 100 0 100 200 100.5 300 300 \
     200 300 3 7 0 0 0 0 0 0 384 0 1 2 3 4 5 6 3 0 0 0 0 0 0 384 3 7 4 5 0 0 0 \
     0 0 0 384 3 2 8 9 7"
  in
  match Formats.Sectors.of_string text with
  | Error error -> Alcotest.fail (Formats.Sectors.error_to_string error)
  | Ok sectors ->
      let ground = Play.Ground.of_sectors sectors in
      let from = place 10. 50. in
      let way = found (Play.Ground.way ground ~from (place 250. 290.)) in
      let least = 2. *. Float.hypot 190. 50. in
      Alcotest.(check bool)
        "close round it" true
        (Float.abs (length ~from way -. least) < 10.)

let test_no_way () =
  let ground =
    ground
      [
        field; rock; field; field;
        field; rock; field; field;
        field; roof; field; field;
      ] [@ocamlformat "disable"]
  in
  let way = Play.Ground.way ground ~from:(place 50. 50.) in
  Alcotest.(check bool)
    "over a wall" true
    (Option.is_none (way (place 350. 50.)));
  Alcotest.(check bool)
    "onto a rock" true
    (Option.is_none (way (place 150. 50.)));
  Alcotest.(check bool)
    "off the map" true
    (Option.is_none (way (place 900. 50.)))

(* Up a slope from 0 to 90, and onto the roof beside it. *)
let test_slope () =
  let ground =
    ground
      [
        field; ("0.9 0 -90", 0, 384); roof; roof;
        rock; rock; rock; rock;
        rock; rock; rock; rock;
      ] [@ocamlformat "disable"]
  in
  let way =
    found
      (Play.Ground.way ground ~from:(place 50. 50.)
         { (place 350. 50.) with z = 90. })
  in
  Alcotest.(check (list (pair (float 0.01) (float 0.01))))
    "level, then up, then level"
    [ (100., 0.); (200., 90.); (300., 90.); (350., 90.) ]
    (List.map (fun (at : Formats.Place.t) -> (at.x, at.z)) way)

let test_shown () =
  let ground = ground [ field; rock; roof; deep; field; field; field; field ] in
  let shown (at : Formats.Place.t) =
    let x, y = Formats.Place.on_map at in
    List.map
      (fun (at : Formats.Place.t) -> Float.round at.z)
      (Play.Ground.shown_at ground ~x ~y)
  in
  let heights = Alcotest.(list (float 0.)) in
  Alcotest.check heights "the ground" [ 0. ] (shown (place 50. 50.));
  Alcotest.check heights "a rock" [] (shown (place 150. 50.));
  Alcotest.check heights "deep water" [] (shown (place 350. 50.));
  (* 90 up is drawn 107 of the ground further away. *)
  Alcotest.check heights "a roof" [ 90. ]
    (shown { (place 250. 50.) with z = 90. });
  let ground = Play.Ground.way ground ~from:(place 50. 50.) in
  Alcotest.(check bool)
    "which is no way up" true
    (Option.is_none (ground { (place 250. 50.) with z = 90. }))

let commando at =
  {
    Play.Mission.animation = "HERO";
    ours = true;
    gait = Walking;
    walk = Walk.standing at ~angle:0.;
  }

let test_orders () =
  let ground = ground (List.init 12 (fun _ -> field)) in
  let far = place 350. 50. in
  let sent ~run one = Play.Order.go ground ~run [ far ] one in
  let gone (one : Play.Mission.one) =
    (Walk.at (Walk.after 10. one.walk)).x -. (Walk.at one.walk).x
  in
  let here = commando (place 50. 50.) in
  let walking = gone (sent ~run:false here) in
  let running = gone (sent ~run:true here) in
  let lying = Play.Order.lie_down here in
  let crawling = gone (sent ~run:true lying) in
  Alcotest.(check bool) "one goes" true (walking > 0.);
  Alcotest.(check bool) "faster running" true (running > walking);
  Alcotest.(check bool) "slower lying down" true (crawling < walking);
  let up = Play.Order.stand_up (sent ~run:false lying) in
  Alcotest.(check (float 0.001)) "and goes on, standing up" walking (gone up);
  let nowhere = Play.Order.go ground ~run:false [ place 900. 0. ] here in
  Alcotest.(check bool) "nowhere to go" false (Walk.moving nowhere.walk)

let test_together () =
  let ground = ground (List.init 12 (fun _ -> field)) in
  let sent =
    Play.Order.go_together ground ~run:false
      [ place 300. 150. ]
      (List.init 3 (fun n -> commando (place (50. +. float_of_int n) 50.)))
  in
  let there =
    List.map
      (fun (one : Play.Mission.one) -> Walk.at (Walk.after 1000. one.walk))
      sent
  in
  let apart (a : Formats.Place.t) (b : Formats.Place.t) =
    Float.hypot (b.x -. a.x) (b.y -. a.y)
  in
  List.iteri
    (fun n a ->
      Alcotest.(check bool) "near" true (apart a (place 300. 150.) < 30.);
      List.iteri
        (fun m b ->
          if m < n then
            Alcotest.(check bool) "each on his own" true (apart a b > 20.))
        there)
    there

let test_bad_ground () =
  let refused text =
    Alcotest.(check bool)
      text true
      (Result.is_error (Formats.Sectors.of_string text))
  in
  refused "";
  refused "2 0 0 1";
  refused "1 0 zero 0";
  refused "3 0 0 1 0 1 1 1 3 0 0 0 0 0 0 384 0 1 3";
  refused "3 0 0 1 0 1 1 1 3 0 0 0 9 0 0 384 0 1 2";
  refused "3 0 0 1 0 1 1 1 2 0 0 0 0 0 0 384 0 1"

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
      ( "ground",
        [
          case "straight on" test_straight;
          case "round a rock" (test_round_it rock);
          case "round a wall" (test_round_it roof);
          case "round deep water" (test_round_it deep);
          case "round a cut corner" test_cut_corner;
          case "no way" test_no_way;
          case "up a slope" test_slope;
          case "under the pointer" test_shown;
          case "damaged" test_bad_ground;
        ] );
      ( "orders",
        [
          case "walk, run and crawl" test_orders; case "together" test_together;
        ] );
      ( "missions",
        [ case "who is where" test_mission; case "damaged" test_bad_mission ] );
    ]
