module Place = Formats.Place
module Walk = Play.Walk

let place x y = { Place.x; y; z = 0. }
let stop ?(wait = 0.) ?angle at = { (Walk.stop at) with wait; angle }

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
  .DATOSFICHEROSMISION [ .BOXTOOLTIP TOY.TIP
    .VOLUMENES TOY.VOL .SECTORES TOY.SEC .WADMAP TOYS
    .INTROSCRIPT TOY.SCR ]
  .BRIEFING [ .TEXTOS TOY.STR ]
  .MAP [ .SCALE 0.5 .XY [ 5 6.5 ] .BITMAP TOY.RLE ]
  .XY [ 30 40 ]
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
  .INTERFACE [ .SUBINTERFACES [
    [ SUBINTERFACEMULTIPLE [ .TOKEN MULTIPLE ] ]
    [ SUBINTERFACEALIADO [ .TOKEN Comando .ITEMS [
      [ .TOKEN IT_PISTOLA ] [ .TOKEN IT_SWITCH .DISPONIBLE NO ] ] ] ] ] ]
]|}

(* What the original does where a script says nothing. *)
let plain =
  {|.FASE0000 [
  .PATRULLAS [ ]
  .ELEMENTOS [
    [ .CLASS BICHO .TOKEN A .XYZ [ 0 0 0 ] .GRAPH [ .ANIM ONE ]
      .ORGANOS [ .VISTA [ Vista01 [ ] ] ]
      .ACCIONES [ [ acVigilar [ ] ] [ acPatrulla [ .PATRULLA [ [
        .RUTA [ [ .XYZ [ 0 0 0 ] ] [ .XYZ [ 30 0 0 ] ] ] ] ] ] ] ] ]
    [ .CLASS BICHO .TOKEN B .XYZ [ 0 0 0 ] .GRAPH [ .ANIM TWO ]
      .ORGANOS [ .VISTA [ Vista01 [ .MOD 100 .ANG 90 ] ] ]
      .ACCIONES [ [ acVigilar [ .ANGBARRIDO 0 ] ] ] ]
    [ .CLASS BICHOALIADO .TOKEN COMANDO .XYZ [ 0 0 0 ] .GRAPH [ .ANIM US ] ]
    [ .CLASS BICHOALIADO .TOKEN LANCHERO .XYZ [ 0 0 0 ] .GRAPH [ .ANIM US ] ] ]
]|}

let macro = function
  | "GUARD" ->
      Some
        {|.CLASS BICHO .VARIABLES [ CAngulo.0 GGrafico.PLAIN AAcPatrulla ]
.ANGULO $Angulo .GRAPH [ .ANIM $Grafico ] .ACCIONES [ [ $AcPatrulla [ ] ] ]|}
  | "NEST" ->
      Some
        {|.VARIABLES [ GGrafico.GUNNER ] .GRAPH [ .ANIM GUN ]
.ELEMENTOS [ [ .CLASS BICHO .GRAPH [ .ANIM $Grafico ]
  .ACCIONES [ [ acMetrallero [ ] ] ] ] ]|}
  | "TOY" ->
      Some
        {|.TIP 1TOY .VOLCOLISION [ CILINDRO [ .R 25 .H 5 ] ]
.GRAPH [ .ANIM BOAT ] .ACCIONES [ [ acVehDescubierto [ ] ]
  [ acPilotaje [ .TIPOVEH BALSA .ATROPELLA 0
    .INFO [ [ .ENTRADA [ 15 -5 0 ] .ANGULOSALIDA 30 ] ] ] ] ]|}
  | _ -> None

let test_mission () =
  match Play.Mission.of_string ~macro mission with
  | Error error -> Alcotest.fail (Play.Mission.error_to_string error)
  | Ok
      {
        ones;
        knapsacks;
        objectives = _;
        notebook;
        briefing;
        tips;
        start;
        volumes;
        sectors;
        pictures;
        intro;
        number = _;
        escape = _;
        point = _;
        par = _;
        alarms = _;
        trips = _;
        strong = _;
        sparks = _;
        pale = _;
        falls = _;
      } ->
      Alcotest.(check (option (pair string (list (float 0.)))))
        "its notebook"
        (Some ("TOY.RLE", [ 0.5; 5.; 6.5 ]))
        (Option.map
           (fun ({ picture; scale; x; y } : Play.Mission.notebook) ->
             (picture, [ scale; x; y ]))
           notebook);
      Alcotest.(check (list (option string)))
        "its words"
        [
          Some "TOY.STR";
          Some "TOY.TIP";
          Some "TOY.VOL";
          Some "TOY.SEC";
          Some "TOYS";
          Some "TOY.SCR";
        ]
        [ briefing; tips; volumes; sectors; pictures; intro ];
      Alcotest.(check (option (pair int int)))
        "where it begins"
        (Some (30, 40))
        start;
      Alcotest.(check (list (pair string (list (pair string bool)))))
        "what the men carry"
        [ ("COMANDO", [ ("IT_PISTOLA", true); ("IT_SWITCH", false) ]) ]
        (List.map
           (fun (man, items) ->
             ( man,
               List.map
                 (fun (item : Play.Mission.item) -> (item.kind, item.at_hand))
                 items ))
           knapsacks);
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
           (fun (one : Play.Mission.one) ->
             (one.animation, Play.Mission.ours one))
           ones);
      Alcotest.(check (list string))
        "the gunner shoots, his gun is a thing" [ "GUNNER" ]
        (List.filter_map
           (fun (one : Play.Mission.one) ->
             match one.role with
             | Soldier { weapon = Nest; _ } -> Some one.animation
             | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _
             | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
                 None)
           ones);
      Alcotest.(check bool)
        "a boat is in his knapsack" true
        (match
           List.concat_map (fun (one : Play.Mission.one) -> one.holds) ones
         with
        | [
         {
           role =
             Vehicle
               {
                 drive = Rowed;
                 speed = 5.;
                 fast = 10.;
                 outline = Round 25.;
                 covered = false;
                 crushes = None;
                 explodes = None;
                 seats = [ { ahead = 15.; aside = -5.; out = 30. } ];
                 called = "1TOY";
                 needs = Some "BALSA";
                 turret = None;
                 shares = false;
                 fittings = [];
               };
           _;
         };
        ] ->
            true
        | _ -> false);
      let after ticks =
        List.map
          (fun (one : Play.Mission.one) ->
            (Walk.at (Walk.after ticks one.walk)).x)
          ones
      in
      Alcotest.(check (list (float 0.001)))
        "where they begin"
        [ 100.; 60.; 1.; 5.; 7.; 7. ]
        (after 0.);
      Alcotest.(check (list (float 0.001)))
        "and where they go"
        [ 115.; 75.; 1.; 15.; 7.; 7. ]
        (after 10.);
      Alcotest.(check (list (float 0.)))
        "the way they face"
        [ 0.; 0.; 135.; 30.; 45.; 45. ]
        (List.map (fun (one : Play.Mission.one) -> Walk.angle one.walk) ones)

(* As the original's trucks are. *)
let test_truck () =
  let script =
    {|.FASE0000 [ .PATRULLAS [ ] .ELEMENTOS [
    [ .CLASS BICHO .TOKEN A .XYZ [ 1 2 3 ] .TIP 0CAM .GRAPH [ .ANIM CAR ]
      .VOLCOLISION [ POLY [ .H 41
        .VERT [ [ 70 30 ] [ -90 30 ] [ -90 -30 ] [ 70 -30 ] ] ] ]
      .ORGANOS [ .MOTOR [ MotorAuto [ .VELMAX 5 .ANGREV 100 ] ] ]
      .ACCIONES [
        [ acExplotaVeh [ .RADIO 200 .DANO 180 .TIEMPO 190
          .IMPACTOS [ .ATROPELLO 1 .DISPARO 20 ] ] ]
        [ acPilotaje [ .TIPOVEH TIERRA .FUERZA 150 .NORMALVEL 6 ] ] ] ] ] ]|}
  in
  match Play.Mission.of_string ~macro script with
  | Ok
      {
        ones =
          [
            {
              role =
                Vehicle
                  {
                    drive = Driven { reverses = 100. };
                    speed = 6.;
                    fast = 10.;
                    outline = Box { ahead = 70.; behind = 90.; aside = 30. };
                    covered = true;
                    crushes = Some 150;
                    explodes =
                      Some
                        {
                          shots = Some 20;
                          falls_to = _;
                          burning = 190;
                          reach = 200.;
                          harm = 180;
                        };
                    seats = [];
                    called = "0CAM";
                    needs = Some "TIERRA";
                    turret = None;
                    shares = false;
                    fittings = [];
                  };
              _;
            };
          ];
        _;
      } ->
      ()
  | Ok _ -> Alcotest.fail "not what the script says"
  | Error error -> Alcotest.fail (Play.Mission.error_to_string error)

(* As the original's houses are: what is the same of all in a macro. *)
let test_houses () =
  let script =
    {|.FASE0000 [ .PATRULLAS [ ] .ELEMENTOS [
    [ .CLASS MACRO .MACRO HOUSE .TOKEN A .XYZ [ 1 2 3 ]
      .Logic [ acCasaLogica [ .TOKENCASA Barn ] ]
      .BOXSELECCIONREL [ -1 -2 30 40 ] ]
    [ .CLASS MACRO .MACRO HOUSE .TOKEN B .XYZ [ 1 2 3 ] .Men 4 ] ] ]|}
  in
  let macro _ =
    Some
      {|.VARIABLES [ ALogic CMen.0 ] .BOXSELECCIONREL [ -5 -6 7 8 ]
.ACCIONES [ [ acCasa [ .CARCEL 0 .NUMREGENSOLDIERS $Men ] ] [ $Logic ] ]|}
  in
  match Play.Mission.of_string ~macro script with
  | Error error -> Alcotest.fail (Play.Mission.error_to_string error)
  | Ok { ones; _ } ->
      let box = Alcotest.(pair (pair int int) (pair int int)) in
      Alcotest.(check (list (triple bool (option string) box)))
        "a place to hide in, and a barracks"
        [
          (true, Some "BARN", ((-1, -2), (30, 40)));
          (false, None, ((-5, -6), (7, 8)));
        ]
        (List.filter_map
           (fun (one : Play.Mission.one) ->
             match one.role with
             | House { hides; building; box = left, top, width, height; _ } ->
                 Some (hides, building, ((left, top), (width, height)))
             | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | Decoy
             | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
                 None)
           ones)

let ground squares =
  match Formats.Sectors.of_string (Made.sectors squares) with
  | Ok sectors -> Play.Ground.of_sectors sectors
  | Error error -> Alcotest.fail (Formats.Sectors.error_to_string error)

let field = ("0 0 0", 0, 384)
let rock = ("0 0 0", 0, 260)
let roof = ("0 0 90", 0, 384)
let deep = ("0 0 0", 3, 384)

let test_plain () =
  match Play.Mission.of_string ~macro plain with
  | Error error -> Alcotest.fail (Play.Mission.error_to_string error)
  | Ok { ones = [ one; two; green_beret; marine ]; _ } ->
      let x ticks = (Walk.at (Walk.after ticks one.walk)).x in
      Alcotest.(check (float 0.001)) "at 1.5" 15. (x 10.);
      Alcotest.(check (float 0.001)) "and round again" 15. (x 50.);
      Alcotest.(check (list (float 0.)))
        "who runs how fast" [ 6.; 5. ]
        [ green_beret.run; marine.run ];
      let ground = ground (List.init 12 (fun _ -> field)) in
      let sees (one : Play.Mission.one) at =
        match one.watch with
        | None -> Alcotest.fail "he has no eyes"
        | Some watch ->
            Play.Watch.sees ground watch ~at:(place 10. 150.) ~body:0.
              { at; lying = false; stoops = false }
      in
      Alcotest.(check bool)
        "as far as it says, twice" true
        (sees two (place 205. 150.));
      Alcotest.(check bool) "and no further" false (sees two (place 215. 150.));
      Alcotest.(check bool)
        "no commando watches" true
        (Option.is_none marine.watch)
  | Ok _ -> Alcotest.fail "not all are in it"

let test_bad_mission () =
  (match Play.Mission.of_string ~macro:(fun _ -> None) mission with
  | Error (No_macro name) -> Alcotest.(check string) "its name" "TOY" name
  | Error (Bad_script _ | Not_a_mission) | Ok _ ->
      Alcotest.fail "a missing macro was passed over");
  match Play.Mission.of_string ~macro "" with
  | Error Not_a_mission -> ()
  | Error (Bad_script _ | No_macro _) | Ok _ ->
      Alcotest.fail "an empty mission was taken"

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
    Play.Mission.name = "COMANDO";
    animation = "HERO";
    role = Commando;
    gait = Walking;
    run = 6.;
    watch = None;
    holds = [];
    rounds = [];
    disguise = None;
    skills = [];
    duty = Play.Mission.at_large;
    captive = false;
    job = None;
    tip = None;
    picked = None;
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
  Alcotest.(check (list (float 0.001)))
    "walking, running, and crawling however he is sent" [ 25.; 60.; 25. ]
    [ walking; running; crawling ];
  let up = Play.Order.stand_up (sent ~run:false lying) in
  Alcotest.(check (float 0.001)) "and goes on, standing up" walking (gone up);
  let nowhere = Play.Order.go ground ~run:false [ place 900. 0. ] here in
  Alcotest.(check bool) "nowhere to go" false (Walk.moving nowhere.walk)

let all_round = { Play.Watch.usual with sweep = 0. }
let guard = Play.Watch.make all_round ~name:"GUARD"

let sees ?(watch = guard) ?(body = 0.) ?(lying = false) ?(at = place 50. 50.)
    ground there =
  Play.Watch.sees ground watch ~at ~body { at = there; lying; stoops = false }

let open_ground = lazy (ground (List.init 12 (fun _ -> field)))

let test_angle () =
  let ground = Lazy.force open_ground in
  let check what expected there =
    Alcotest.(check bool) what expected (sees ground there)
  in
  check "in front" true (place 250. 50.);
  check "behind" false (place 10. 50.);
  (* 35 degrees to each side, where 200 away is 140 across. *)
  check "just within" true (place 250. 180.);
  (* By his shoulder. *)
  check "and half within" true (place 250. 200.);
  check "beyond it" false (place 250. 220.);
  Alcotest.(check bool)
    "once he turns" true
    (sees ground ~body:90. (place 50. 250.))

let test_range () =
  let ground = Lazy.force open_ground in
  let watch = Play.Watch.make { all_round with range = 200. } ~name:"GUARD" in
  let sees ?lying there = sees ~watch ?lying ground there in
  Alcotest.(check (list bool))
    "near, far and too far, standing" [ true; true; false ]
    [ sees (place 140. 50.); sees (place 240. 50.); sees (place 260. 50.) ];
  Alcotest.(check (list bool))
    "and lying down" [ true; false; false ]
    (List.map (fun x -> sees ~lying:true (place x 50.)) [ 140.; 240.; 260. ])

let test_hidden () =
  let behind obstacle =
    ground [ field; obstacle; field; field; field; field; field; field ]
  in
  let there = place 350. 50. in
  let low = ("0 0 10", 0, 384) in
  let cliff = ("0 0 0", 0, 276) in
  Alcotest.(check (list bool))
    "by a wall, a cliff, and not by a rock one sees over or water"
    [ false; false; true; true ]
    (List.map
       (fun obstacle -> sees (behind obstacle) there)
       [ roof; cliff; rock; deep ]);
  let just_behind = place 215. 50. in
  Alcotest.(check (list bool))
    "lying down behind a low wall, but not far behind it" [ true; false; true ]
    [
      sees (behind low) just_behind;
      sees ~lying:true (behind low) just_behind;
      sees ~lying:true (behind low) there;
    ];
  let roofed x = sees (behind roof) { (place x 50.) with z = 90. } in
  Alcotest.(check (list bool))
    "on a roof, from the ground: at its edge, not further in" [ true; false ]
    [ roofed 105.; roofed 150. ];
  Alcotest.(check bool)
    "and from it, over its edge" true
    (sees ~at:{ (place 195. 50.) with z = 90. } (behind roof) there);
  Alcotest.(check bool)
    "but not right below it" false
    (sees ~at:{ (place 110. 50.) with z = 90. } (behind roof) (place 210. 50.))

let test_sweep () =
  let ground = Lazy.force open_ground in
  let watch = Play.Watch.make Play.Watch.usual ~name:"GUARD" in
  let rec over n watch =
    if n = 0 then []
    else
      sees ~watch ground (place 100. 130.)
      :: over (n - 1) (Play.Watch.look watch None)
  in
  (* 58 degrees to one side: within reach of a head that turns, not for long. *)
  let seen = List.length (List.filter Fun.id (over 100 watch)) in
  Alcotest.(check bool) "now and then" true (seen > 20 && seen < 80)

let test_holds () =
  let ground = Lazy.force open_ground in
  let behind = place 10. 150. in
  let watching = Play.Watch.look guard (Some behind) in
  Alcotest.(check bool)
    "his eyes stay on him" true
    (sees ~watch:watching ground behind);
  let rec unseen n watch =
    if n = 0 then watch else unseen (n - 1) (Play.Watch.look watch None)
  in
  Alcotest.(check (list bool))
    "until he has not been seen for four looks" [ true; true; false ]
    (List.map (fun n -> Play.Watch.watching (unseen n watching)) [ 0; 3; 4 ])

(* What is shown of a view is what is seen: each place of it, and no other. *)
let test_view () =
  let hilly =
    ground
      [
        field; field; roof; field;
        field; ("0.2 0 -20", 0, 384); field; rock;
        field; ("0 0 25", 0, 384); field; field;
      ] [@ocamlformat "disable"]
  in
  let at = place 20. 150. in
  let patches = Play.Watch.view hilly guard ~at ~body:0. in
  let within (p : Formats.Place.t) outline =
    match outline with
    | [] -> false
    | first :: _ ->
        let rec sides = function
          | a :: (b :: _ as rest) -> (a, b) :: sides rest
          | [ last ] -> [ (last, first) ]
          | [] -> []
        in
        let values =
          List.map
            (fun ((a : Formats.Place.t), (b : Formats.Place.t)) ->
              ((b.x -. a.x) *. (p.y -. a.y)) -. ((b.y -. a.y) *. (p.x -. a.x)))
            (sides outline)
        in
        List.for_all (fun v -> v >= 0.) values
        || List.for_all (fun v -> v <= 0.) values
  in
  let wrong = ref 0 and shown = ref 0 and asked = ref 0 in
  for x = 2 to 38 do
    for y = 1 to 29 do
      let x = float_of_int x *. 10.1 and y = float_of_int y *. 10.1 in
      (* On top of what is there: the slope and the roofs stand in columns. *)
      let z =
        if x > 200. && x < 300. && y < 100. then 90.
        else if x > 100. && x < 200. && y > 100. && y < 200. then
          (0.2 *. x) -. 20.
        else if x > 100. && x < 200. && y >= 200. then 25.
        else 0.
      in
      let there = { Formats.Place.x; y; z } in
      let drawn =
        List.exists
          (fun (patch : Play.Watch.patch) -> within there patch.outline)
          patches
      in
      incr asked;
      if drawn then incr shown;
      if not (Bool.equal drawn (sees ~at hilly there)) then incr wrong
    done
  done;
  Alcotest.(check bool) "some of it" true (!shown > 100 && !shown < !asked - 100);
  (* At its sides, where half a man is enough to be seen. *)
  Alcotest.(check bool) "what is seen" true (!wrong * 20 < !asked)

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
      ( "eyes",
        [
          case "to each side" test_angle;
          case "how far" test_range;
          case "what hides one" test_hidden;
          case "turn from side to side" test_sweep;
          case "stay on whom they see" test_holds;
          case "as they are shown" test_view;
        ] );
      ( "missions",
        [
          case "who is where" test_mission;
          case "its houses" test_houses;
          case "a truck" test_truck;
          case "where it says nothing" test_plain;
          case "damaged" test_bad_mission;
        ] );
    ]
