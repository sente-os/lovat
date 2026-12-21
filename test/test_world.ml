module Mission = Play.Mission
module World = Play.World
module Walk = Play.Walk

let place = Arena.place
let field = Arena.field
let rock = Arena.rock
let ground = Arena.ground
let open_field = Arena.open_field
let one = Arena.one
let green_beret = Arena.green_beret
let marine = Arena.marine
let soldier = Arena.soldier
let every_blast = Arena.every_blast
let barrel = Arena.barrel
let station = Arena.station
let world = Arena.world
let person = Arena.person
let health = Arena.health
let alive = Arena.alive
let at = Arena.at
let heard = Arena.heard
let near = Arena.near
let holding = Arena.holding

let test_pistol () =
  let began =
    holding "IT_PISTOLA" (world [ green_beret 50. 150.; soldier 250. 150. ])
  in
  let shot world = World.after 10. (World.use world 0 ~on:1 ~run:false) in
  let once = shot began in
  Alcotest.check near "40 of a hundred" 0.6 (health once 1);
  Alcotest.(check bool)
    "heard" true
    (List.exists (String.equal "PISTOLA") (heard once));
  let thrice = shot (shot once) in
  Alcotest.(check bool) "dead of the third" false (alive thrice 1)

let test_aim () =
  let aims ?ground x =
    World.aims
      (holding "IT_PISTOLA"
         (world ?ground [ green_beret 50. 150.; soldier x 150. ]))
      0 ~at:1
  in
  let is what expected found =
    Alcotest.(check bool)
      what true
      (match (expected, found) with
      | `Yes, Some `Yes | `No, Some `No -> true
      | _, _ -> false)
  in
  is "300 away" `Yes (aims 350.);
  is "further" `No (aims 351.);
  let wall = List.init 12 (fun n -> if n mod 4 = 1 then rock else field) in
  is "behind a rock" `No (aims ~ground:(ground wall) 250.);
  let began = world [ green_beret 50. 150.; soldier 60. 150. ] in
  Alcotest.(check bool)
    "nothing in hand" true
    (Option.is_none (World.aims began 0 ~at:1))

let test_knife () =
  let began =
    world [ green_beret 50. 150.; soldier 150. 150.; soldier 300. 150. ]
  in
  let sent = World.use (holding "IT_CUCHILLO" began) 0 ~on:1 ~run:false in
  (* 78 to go at 2.5 a tick, and six more. *)
  Alcotest.(check bool)
    "not before he is there" true
    (alive (World.after 35. sent) 1);
  let done_ = World.after 45. sent in
  Alcotest.(check bool) "dead" false (alive done_ 1);
  Alcotest.(check bool)
    "with nobody the wiser" true
    (Float.equal (at (World.after 100. done_) 2).x 300.)

let test_shot_at () =
  let began = world [ green_beret 250. 150.; soldier 50. 150. ] in
  let still = World.after 200. began in
  Alcotest.check near "one who stands still is spared" 1. (health still 0);
  let walked =
    World.after 20. (World.go began [ 0 ] ~run:false [ place 250. 250. ])
  in
  Alcotest.check near "one who walks is hit" (170. /. 200.) (health walked 0)

let test_round () =
  (* With no eyes, so that he does not stop at whom he finds there. *)
  let blind = { (soldier ~angle:90. 150. 250.) with Mission.watch = None } in
  let began =
    holding "IT_PISTOLA"
      (world [ green_beret 350. 50.; blind; soldier 390. 50. ])
  in
  let away = World.after 30. (World.use began 0 ~on:2 ~run:false) in
  Alcotest.(check bool) "gone to look" true ((at away 1).x > 200.);
  let back = World.after 2000. away in
  Alcotest.check near "back" 150. (at back 1).x;
  Alcotest.check near "and facing as he did" 90.
    (match person back 1 with
    | Some { one; _ } -> Walk.angle one.walk
    | None -> -1.)

let test_load () =
  let began =
    holding "IT_MANO"
      (world [ green_beret 50. 150.; barrel 150. 150.; marine 50. 50. ])
  in
  let carrying = World.after 60. (World.use began 0 ~on:1 ~run:true) in
  Alcotest.(check bool)
    "it is off the ground" true
    (Option.is_none (person carrying 1));
  let from = at carrying 0 in
  let went =
    World.after 10. (World.go carrying [ 0 ] ~run:true [ place 50. 150. ])
  in
  Alcotest.check near "he can't run with it" 25. (from.x -. (at went 0).x);
  let put = World.take went 0 None in
  let there = at put 1 and him = at put 0 in
  Alcotest.check near "beside him" 20.
    (Float.hypot (there.x -. him.x) (there.y -. him.y));
  let other = World.take began 2 (Some "IT_MANO") in
  let other = World.after 100. (World.use other 2 ~on:1 ~run:false) in
  Alcotest.(check bool)
    "nobody else lifts one" true
    (Option.is_some (person other 1))

let shoot_barrel ?ground ?objectives others =
  let began =
    holding "IT_PISTOLA"
      (world ?ground ?objectives
         (green_beret 10. 150. :: barrel 200. 150. :: others))
  in
  World.use began 0 ~on:1 ~run:false

let test_barrels () =
  let blown =
    World.after 10.
      (shoot_barrel
         [
           soldier 300. 150.;
           soldier 350. 290.;
           barrel 200. 60.;
           soldier 200. 10.;
         ])
  in
  Alcotest.(check (list bool))
    "who lives" [ false; true; false ]
    (List.map (alive blown) [ 2; 3; 5 ]);
  Alcotest.(check bool)
    "the other blew up too" true
    (Option.is_none (person blown 4));
  let walls =
    List.init 12 (fun n ->
        if n mod 4 = 2 && n <> 6 then ("0 0 90", 0, 384) else field)
  in
  let sheltered =
    World.after 10. (shoot_barrel ~ground:(ground walls) [ soldier 310. 90. ])
  in
  Alcotest.(check bool) "a house is shelter" true (alive sheltered 2)

let outcome =
  Alcotest.testable
    (fun ppf -> function
      | World.Won -> Format.pp_print_string ppf "won"
      | Lost -> Format.pp_print_string ppf "lost")
    (fun a b ->
      match (a, b) with
      | World.Won, World.Won | Lost, Lost -> true
      | (Won | Lost), _ -> false)

(* A station stands in the middle of what stops every look to it. *)
let test_end () =
  let house = List.init 12 (fun n -> if n = 6 then rock else field) in
  let ends = Alcotest.(check (option outcome)) in
  let shot others =
    shoot_barrel ~objectives:[ "RADIO" ] (station 290. 150. :: others)
  in
  ends "not at once" None (World.outcome (World.after 40. (shot [])));
  ends "once it has burnt out" (Some Won)
    (World.outcome (World.after 60. (shot [])));
  ends "in a house of its own" (Some Won)
    (World.outcome
       (World.after 60.
          (shoot_barrel ~ground:(ground house) ~objectives:[ "RADIO" ]
             [
               one ~name:"RADIO"
                 (Station
                    {
                      shape = Ring 10.;
                      radius = 10.;
                      damage = 200;
                      lasts = 50;
                      ruin = [];
                      falls_to = every_blast;
                      blast = By_house;
                      sends = None;
                      after = None;
                      relays = None;
                    })
                 250. 190.;
             ])));
  ends "with a man beside it" (Some Lost)
    (World.outcome (World.after 60. (shot [ marine 390. 150. ])));
  let safe =
    world ~objectives:[ "RADIO" ] [ green_beret 50. 150.; station 200. 150. ]
  in
  let shot = World.use (holding "IT_PISTOLA" safe) 0 ~on:1 ~run:false in
  ends "a shot does nothing to it" None (World.outcome (World.after 100. shot));
  ends "nothing to blow up" None
    (World.outcome (World.after 10. (world [ green_beret 50. 150. ])))

let dinghy =
  one ~name:"BALSA"
    (Vehicle
       {
         drive = Rowed;
         speed = 5.;
         fast = 10.;
         outline = Round 30.;
         covered = false;
         crushes = None;
         explodes = None;
         called = "1ZOD";
         needs = Some "BALSA";
         turret = None;
         shares = false;
         fittings = [];
         seats =
           [
             { ahead = 15.; aside = 0.; out = 30. };
             { ahead = -15.; aside = 6.; out = -60. };
           ];
       })

(* Land, a river 200 wide, and land. *)
let river =
  ground
    (List.init 12 (fun n ->
         if n mod 4 = 1 || n mod 4 = 2 then ("0 0 0", 3, 384) else field))

(* The same, where one can stand in the water. *)
let shallows =
  ground
    (List.init 12 (fun n ->
         if n mod 4 = 1 || n mod 4 = 2 then ("0 0 0", 1, 384) else field))

let aboard world number =
  match person world number with Some { aboard; _ } -> aboard | None -> false

let test_boat () =
  let began =
    world ~ground:river
      [
        green_beret 50. 150.; marine 50. 50.; dinghy 125. 150.; soldier 350. 20.;
      ]
  in
  Alcotest.(check bool)
    "there is no way on foot" true
    (Float.equal
       (at
          (World.after 200.
             (World.go began [ 0 ] ~run:false [ place 350. 150. ]))
          0)
         .x
       50.);
  let in_it =
    List.fold_left
      (fun world n ->
        World.after 100. (World.embark world n ~vehicle:2 ~run:false))
      began [ 0; 1 ]
  in
  Alcotest.(check (list bool))
    "both are in it" [ true; true ]
    (List.map (aboard in_it) [ 0; 1 ]);
  let row who = World.go in_it [ who ] ~run:false ~water:(place 275. 150.) [] in
  Alcotest.check near "only the marine rows" 125.
    (at (World.after 50. (row 0)) 2).x;
  let across = World.after 60. (row 1) in
  Alcotest.(check bool) "it is across" true ((at across 2).x > 260.);
  Alcotest.(check bool) "and they with it" true ((at across 0).x > 240.);
  let out =
    World.after 60. (World.go across [ 0; 1 ] ~run:false [ place 360. 150. ])
  in
  Alcotest.(check (list bool))
    "both get out" [ false; false ]
    (List.map (aboard out) [ 0; 1 ]);
  Alcotest.(check bool) "and walk on" true ((at out 0).x > 330.)

let truck =
  one ~name:"CAMION"
    (Vehicle
       {
         drive = Driven { reverses = 110. };
         speed = 5.;
         fast = 10.;
         outline = Box { ahead = 70.; behind = 90.; aside = 30. };
         covered = true;
         crushes = Some 150;
         explodes =
           Some
             {
               shots = Some 3;
               falls_to = every_blast;
               burning = 200;
               reach = 200.;
               harm = 180;
             };
         seats =
           [
             { ahead = 35.; aside = -30.; out = 0. };
             { ahead = 35.; aside = 30.; out = 0. };
           ];
         called = "0CAM";
         needs = Some "TIERRA";
         turret = None;
         shares = false;
         fittings = [];
       })

let photograph = Some "IT_CARA"
let wide_field = ground ~side:300 (List.init 12 (fun _ -> field))

(* One who can drive it, in it, and the other men who are there. *)
let in_truck ?(ground = wide_field) others =
  let driver = one ~name:"CONDUC" Commando 300. 250. in
  let began =
    world ~ground ([ driver; green_beret 300. 350.; truck 300. 300. ] @ others)
  in
  List.fold_left
    (fun world n ->
      World.after 60. (World.embark world n ~vehicle:2 ~run:false))
    began [ 1; 0 ]

let test_truck () =
  let in_it = in_truck [] in
  Alcotest.(check (list bool))
    "both are in it" [ true; true ]
    (List.map (aboard in_it) [ 0; 1 ]);
  Alcotest.(check (list string))
    "with his photograph at hand" [ "IT_CARA" ]
    (match person in_it 0 with Some { things; _ } -> things | None -> []);
  let go ?(who = 0) ?(run = false) world x y =
    World.go world [ who ] ~run [ place x y ]
  in
  Alcotest.check near "only the driver drives" 300.
    (at (World.after 50. (go ~who:1 in_it 800. 300.)) 2).x;
  Alcotest.check near "at 5 a tick" 400.
    (at (World.after 20. (go in_it 800. 300.)) 2).x;
  Alcotest.check near "or at 10" 500.
    (at (World.after 20. (go ~run:true in_it 800. 300.)) 2).x;
  let there = World.after 200. (go in_it 800. 600.) in
  Alcotest.(check bool)
    "round a bend" true
    (let there = at there 2 in
     Float.hypot (there.x -. 800.) (there.y -. 600.) < 10.);
  let back = World.after 10. (go in_it 110. 300.) in
  Alcotest.check near "backwards" 250. (at back 2).x;
  let moving = World.take back 1 photograph in
  Alcotest.(check bool) "nobody jumps off it" true (aboard moving 1);
  let out = World.after 1. (World.take there 1 photograph) in
  Alcotest.(check (list bool))
    "one gets out" [ true; false ]
    (List.map (aboard out) [ 0; 1 ])

let test_run_over () =
  let in_it = in_truck [ soldier 600. 300. ] in
  let go run =
    World.after 80. (World.go in_it [ 0 ] ~run [ place 800. 300. ])
  in
  let alive world =
    match person world 3 with Some { alive; _ } -> alive | None -> false
  in
  let slow = go false and fast = go true in
  Alcotest.(check bool) "he stops it" true (alive slow && (at slow 2).x < 530.);
  Alcotest.(check bool)
    "or is run over" true
    ((not (alive fast)) && (at fast 2).x > 780.);
  (* A wall across the way. *)
  let walled =
    ground ~side:300
      (List.init 12 (fun n -> if n mod 4 = 2 then ("0 0 80", 0, 384) else field))
  in
  let stopped =
    World.after 80.
      (World.go
         (in_truck ~ground:walled [])
         [ 0 ] ~run:false
         [ place 1100. 300. ])
  in
  let x = (at stopped 2).x in
  Alcotest.(check bool) "a wall stops it" true (x > 500. && x <= 530.)

(* Three shots or one blast, and it goes with all who are in it. *)
let test_wreck () =
  let whole world number =
    match person world number with Some { alive; _ } -> alive | None -> false
  in
  let shot = World.after 60. (in_truck [ soldier ~angle:180. 600. 300. ]) in
  Alcotest.(check (list bool))
    "shot at, with both in it" [ false; false; false ]
    (List.map (whole shot) [ 0; 1; 2 ]);
  let gunner = green_beret 300. 600. in
  let began =
    holding "IT_PISTOLA"
      (world ~ground:wide_field [ gunner; barrel 300. 400.; truck 300. 300. ])
  in
  let after = World.after 20. (World.use began 0 ~on:1 ~run:false) in
  Alcotest.(check bool) "a barrel wrecks it" false (whole after 2);
  let tried = World.after 60. (World.embark after 0 ~vehicle:2 ~run:false) in
  Alcotest.(check bool) "nobody gets into that" false (aboard tried 0)

let white = ground ~side:300 (List.init 12 (fun _ -> ("0 0 0", 2, 384)))

let test_prints () =
  let walked ground =
    World.after 100.
      (World.go
         (world ~ground [ green_beret 300. 300. ])
         [ 0 ] ~run:false
         [ place 500. 300. ])
  in
  let count world = List.length (World.prints world) in
  Alcotest.(check int) "none on grass" 0 (count (walked wide_field));
  Alcotest.(check int) "one in five" 40 (count (walked white));
  Alcotest.(check int) "they fade" 0 (count (World.after 500. (walked white)));
  (* He runs across behind a soldier, who then turns and finds his track. *)
  let soldier_then ground =
    let guard =
      let stop x angle =
        { (Walk.stop (place x 300.)) with wait = 110.; angle = Some angle }
      in
      {
        (soldier 600. 300.) with
        walk =
          Walk.along
            [ stop 600. 0.; stop 601. 180. ]
            Round ~speed:1. ~from:(place 600. 300.) ~angle:0.;
      }
    in
    let began = world ~ground [ green_beret 480. 180.; guard ] in
    let gone = World.go began [ 0 ] ~run:true [ place 480. 800. ] in
    match person (World.after 190. gone) 1 with
    | Some { one; aims_at; _ } -> (Walk.angle one.walk, aims_at)
    | None -> (0., None)
  in
  let way = Alcotest.(pair (float 1.) (option int)) in
  Alcotest.check way "he looks on where there are none" (180., None)
    (soldier_then wide_field);
  Alcotest.check way "in snow he finds who left them" (104., Some 0)
    (soldier_then white)

let test_fold () =
  let things world number =
    match person world number with Some { things; _ } -> things | None -> []
  in
  let folded ?(by = 1) began =
    let held = World.after 5. (World.take began by (Some "IT_MANO")) in
    World.after 150. (World.use held by ~on:2 ~run:false)
  in
  let began =
    world ~ground:river
      ~things:[ ("COMANDO", [ "IT_MANO" ]); ("LANCHERO", [ "IT_MANO" ]) ]
      [ green_beret 60. 50.; marine 60. 150.; dinghy 135. 150. ]
  in
  let in_hand = folded began in
  Alcotest.(check bool) "it is gone" true (Option.is_none (person in_hand 2));
  Alcotest.(check (list string))
    "into his knapsack" [ "IT_BALSA"; "IT_MANO" ] (things in_hand 1);
  Alcotest.(check bool)
    "the marine's alone" true
    (Option.is_some (person (folded ~by:0 began) 2));
  let launched world = World.after 30. (World.take world 1 (Some "IT_BALSA")) in
  Alcotest.(check bool)
    "not on land" true
    (Option.is_none (person (launched in_hand) 2));
  (* He begins with one, in the water. *)
  let carrier = { (marine 150. 150.) with holds = [ dinghy 0. 0. ] } in
  let afloat =
    launched
      (world ~ground:shallows
         ~things:[ ("LANCHERO", [ "IT_BALSA" ]) ]
         [ green_beret 60. 50.; carrier ])
  in
  Alcotest.check near "before him" 191. (at afloat 2).x;
  Alcotest.(check (list string)) "and not in it" [] (things afloat 1);
  let in_it = World.after 60. (World.embark afloat 1 ~vehicle:2 ~run:false) in
  Alcotest.(check bool) "he gets in" true (aboard in_it 1)

let test_puncture () =
  let shot ?(after = 60.) ground =
    World.after after
      (World.use
         (holding "IT_PISTOLA"
            (world ~ground [ green_beret 60. 150.; dinghy 160. 150. ]))
         0 ~on:1 ~run:false)
  in
  let there world = Option.is_some (person world 1) in
  Alcotest.(check bool)
    "it does not sink at once" true
    (there (shot ~after:12. river));
  Alcotest.(check bool) "but soon on deep water" false (there (shot river));
  let aground = shot shallows in
  Alcotest.(check bool) "never in the shallows" true (there aground);
  Alcotest.(check bool)
    "where nobody gets in" false
    (aboard (World.after 100. (World.embark aground 0 ~vehicle:1 ~run:false)) 0);
  (* So near that he is in it before the soldier fires. *)
  let in_it =
    World.after 8.
      (World.embark
         (world ~ground:shallows
            [
              green_beret 85. 150.;
              dinghy 135. 150.;
              soldier ~angle:180. 350. 150.;
            ])
         0 ~vehicle:1 ~run:true)
  in
  Alcotest.(check bool) "he is in it" true (aboard in_it 0);
  let killed = World.after 600. in_it in
  Alcotest.(check bool) "he is shot" false (alive killed 0);
  Alcotest.(check bool) "and it is holed" false (alive killed 1)

(* What burns, and what is left of it. *)
let test_fire () =
  let wrecked =
    World.after 20.
      (World.use
         (holding "IT_PISTOLA"
            (world ~ground:wide_field
               [ green_beret 300. 600.; barrel 300. 400.; truck 300. 300. ]))
         0 ~on:1 ~run:false)
  in
  Alcotest.(check int) "a crater" 1 (List.length (World.craters wrecked));
  Alcotest.(check bool)
    "the truck burns" true
    (List.length (World.flames wrecked) > 5);
  Alcotest.(check int)
    "and goes out" 0
    (List.length (World.flames (World.after 250. wrecked)))

(* Its door at 250, 150. *)
let house ?(hides = true) ?building () =
  one
    (House
       { hides; jail = false; reserve = 0; building; box = (-15, -55, 31, 50) })
    250. 150.

let indoors world number =
  match person world number with
  | Some { indoors; _ } -> indoors
  | None -> false

let enter ?(who = 0) world = World.enter world who ~house:1 ~run:false

let test_house () =
  let began = world [ green_beret 50. 150.; house (); marine 50. 50. ] in
  (* 178 to walk at 2.5 a tick, and the door opens in 6. *)
  let sent = enter began in
  let inside ticks = indoors (World.after ticks sent) 0 in
  Alcotest.(check (list bool))
    "once he is there and it is open" [ false; false; true ]
    (List.map inside [ 60.; 75.; 90. ]);
  let hidden = World.after 200. sent in
  let dropped = World.after 10. (World.take hidden 0 (Some "IT_PISTOLA")) in
  Alcotest.(check bool)
    "he takes nothing in hand there" true
    (match person dropped 0 with
    | Some { tool = None; _ } -> true
    | Some { tool = Some _; _ } | None -> false);
  let told = World.go hidden [ 0 ] ~run:false [ place 250. 50. ] in
  Alcotest.(check (list bool))
    "out once it is open again" [ true; false ]
    (List.map (fun ticks -> indoors (World.after ticks told) 0) [ 3.; 10. ]);
  let gone = at (World.after 100. told) 0 in
  Alcotest.(check (list near)) "and on" [ 250.; 50. ] [ gone.x; gone.y ];
  let both =
    World.after 200.
      (World.go
         (World.after 200. (enter ~who:2 hidden))
         [ 0; 2 ] ~run:false
         [ place 250. 50. ])
  in
  Alcotest.(check (list bool))
    "two come out together" [ false; false ]
    (List.map (indoors both) [ 0; 2 ]);
  Alcotest.(check bool)
    "each to a spot of his own" true
    (Float.hypot
       ((at both 0).x -. (at both 2).x)
       ((at both 0).y -. (at both 2).y)
    > 10.);
  Alcotest.(check bool)
    "no barracks hides him" false
    (indoors
       (World.after 200.
          (enter (world [ green_beret 50. 150.; house ~hides:false () ])))
       0)

(* Nobody sees him in there, nor does a blast reach him: but he goes with the
   building. *)
let test_house_shelters () =
  let within ones =
    World.after 100. (enter (world (green_beret 230. 150. :: ones)))
  in
  let seen = within [ house (); soldier ~angle:0. 150. 250. ] in
  let turned = World.after 600. seen in
  Alcotest.check near "not seen" 1. (health turned 0);
  let shot x =
    let before = within [ house (); barrel x 150.; marine 50. 150. ] in
    let held = World.after 10. (World.take before 3 (Some "IT_PISTOLA")) in
    World.after 10. (World.use held 3 ~on:2 ~run:false)
  in
  Alcotest.(check bool)
    "the barrel is gone" true
    (Option.is_none (person (shot 200.) 2));
  Alcotest.check near "a blast does nothing to him" 1. (health (shot 200.) 0);
  let building = { (station 390. 150.) with name = "CASA01A" } in
  let began =
    within
      [
        house ~building:"CASA01A" ();
        building;
        barrel 350. 150.;
        marine 50. 150.;
      ]
  in
  let held = World.after 10. (World.take began 4 (Some "IT_PISTOLA")) in
  let down = World.after 20. (World.use held 4 ~on:3 ~run:false) in
  Alcotest.(check bool) "dead with it" false (alive down 0);
  Alcotest.(check bool) "and it is gone" true (Option.is_none (person down 1))

(* One who saw him go in goes in after him. *)
let test_house_searched () =
  let watched =
    enter
      (world [ green_beret 230. 150.; house (); soldier ~angle:180. 390. 150. ])
  in
  let after ticks = World.after ticks watched in
  Alcotest.(check bool) "he goes in" true (indoors (after 12.) 0);
  Alcotest.(check bool) "and the soldier too" true (indoors (after 70.) 2);
  Alcotest.(check bool) "who shoots him" false (alive (after 400.) 0);
  let left =
    World.after 100.
      (World.go (World.after 30. watched) [ 0 ] ~run:true [ place 50. 50. ])
  in
  Alcotest.(check bool)
    "nobody stays in an empty one" false
    (indoors (World.after 1000. left) 2)

let says = Alcotest.(list (pair int string))

let said world =
  let name : Play.Voice.line -> string = function
    | Chosen -> "chosen"
    | Goes -> "goes"
    | Does -> "does"
    | Refuses -> "refuses"
    | Hurt -> "hurt"
    | Dies -> "dies"
  in
  List.map (fun (n, line) -> (n, name line)) (World.said (World.after 1. world))

let test_said () =
  let began =
    world
      ~things:[ ("COMANDO", [ "IT_PISTOLA" ]) ]
      ~ground:river
      [ green_beret 50. 150.; soldier 390. 150. ]
  in
  let go ?(run = false) x = World.go began [ 0 ] ~run [ place x 150. ] in
  Alcotest.check says "he goes" [ (0, "goes") ] (said (go 50.));
  Alcotest.check says "but not over water" [ (0, "refuses") ] (said (go 350.));
  Alcotest.check says "the second click of two" [] (said (go ~run:true 50.));
  Alcotest.check says "once" [] (said (World.after 1. (go 50.)));
  Alcotest.check says "he takes it"
    [ (0, "does") ]
    (said (World.take began 0 (Some "IT_PISTOLA")));
  let held = World.after 10. (World.take began 0 (Some "IT_PISTOLA")) in
  Alcotest.check says "he is out of range"
    [ (0, "does"); (0, "refuses") ]
    (said (World.use (World.stand_up held 0) 0 ~on:1 ~run:false))

(* Each man begins at his own place in the order, and what there is no sound for
   is passed over. *)
let test_lines () =
  let lines ~has name line count =
    let rec go t left =
      if left = 0 then []
      else
        let t, said = Play.Voice.next t ~has name line in
        Option.value said ~default:"" :: go t (left - 1)
    in
    go Play.Voice.start count
  in
  let check = Alcotest.(check (list string)) in
  check "in the original's order"
    [ "GBMV01"; "GBMV02"; "GBMV03"; "GBMV04"; "GBMV02"; "GBMV04" ]
    (lines ~has:(fun _ -> true) "COMANDO" Goes 6);
  check "one that is missing"
    [ "MASD03"; "MASD02"; "MASD01" ]
    (lines
       ~has:(fun name -> not (String.equal name "MASD04"))
       "LANCHERO" Hurt 3);
  check "nothing to say" [ "" ] (lines ~has:(fun _ -> false) "CONDUC" Dies 1);
  check "nobody" [ "" ] (lines ~has:(fun _ -> true) "PERRO" Dies 1)

(* A ridge right across, 70 high, that can be climbed. *)
let ridge =
  ground
    (List.init 12 (fun n -> if n mod 4 = 1 then ("0 0 70", 0, 448) else field))

let test_climb () =
  let began = world ~ground:ridge [ green_beret 50. 150.; marine 50. 50. ] in
  let sent = World.go began [ 0; 1 ] ~run:false [ place 250. 150. ] in
  (* 45 to the wall, a climb of 23 slow ticks, 6 and 5 more. *)
  Alcotest.(check bool)
    "he climbs slowly" true
    (let height = (at (World.after 35. sent) 0).z in
     height > 20. && height < 45.);
  Alcotest.(check (option string))
    "and looks it" (Some "ESCALAR_CICLICO")
    (match person (World.after 35. sent) 0 with
    | Some { move = Some move; _ } -> Some move.name
    | Some { move = None; _ } | None -> None);
  let there = World.after 400. sent in
  Alcotest.check near "over it" 250. (at there 0).x;
  Alcotest.check near "and down again" 0. (at there 0).z;
  Alcotest.check near "nobody else is" 50. (at there 1).x;
  let again =
    World.go (World.after 35. sent) [ 0 ] ~run:false [ place 350. 250. ]
  in
  Alcotest.check near "sent elsewhere from the wall" 350.
    (at (World.after 400. again) 0).x

(* A terrace from 100 to 200 down, 70 high, whose near side is seen: from 75 to
   129 down the map's picture. *)
let terrace =
  ground
    (List.init 12 (fun n -> if n / 4 = 1 then ("0 0 70", 0, 448) else field))

let test_walls_at () =
  let count what expected ~x ~y =
    Alcotest.(check int)
      what expected
      (List.length (Play.Ground.walls_at terrace ~x ~y))
  in
  count "on its side" 1 ~x:150 ~y:100;
  count "on the ground before it" 0 ~x:150 ~y:140;
  count "on its top, before the side behind it" 0 ~x:150 ~y:40;
  count "a side seen edge on is none" 0 ~x:100 ~y:300;
  match Play.Ground.walls_at terrace ~x:130 ~y:100 with
  | [ { foot; top } ] ->
      Alcotest.check near "where it is pointed at" 130. foot.x;
      Alcotest.check near "from before it" 205. foot.y;
      Alcotest.check near "onto it" 195. top.y;
      Alcotest.check near "70 up" 70. top.z
  | [] | _ :: _ -> Alcotest.fail "one wall is there"

(* Neither has the flag: the file's last list names two of them. *)
let test_wall_between_a_pair () =
  let ground =
    ground
      ~pairs:[ (5, 9) ]
      (List.init 12 (fun n -> if n / 4 = 1 then ("0 0 70", 0, 384) else field))
  in
  let count x = List.length (Play.Ground.walls_at ground ~x ~y:100) in
  Alcotest.(check int) "between the two" 1 (count 150);
  Alcotest.(check int) "and nowhere else" 0 (count 250)

let test_climb_pointed_at () =
  let walls = Play.Ground.walls_at terrace ~x:130 ~y:100 in
  let began =
    world ~ground:terrace [ green_beret 150. 250.; marine 50. 250. ]
  in
  let climb who world = World.climb world who walls ~run:false in
  Alcotest.(check bool) "he can" true (World.can_climb began 0);
  Alcotest.(check bool) "the marine can't" false (World.can_climb began 1);
  Alcotest.(check bool)
    "on the wall" true
    (World.on_wall (World.after 35. (climb 0 began)) 0);
  let up = World.after 200. (climb 0 began) in
  Alcotest.check near "up" 70. (at up 0).z;
  Alcotest.check near "there" 130. (at up 0).x;
  Alcotest.(check bool) "and off it" false (World.on_wall up 0);
  let down = World.after 200. (climb 0 up) in
  Alcotest.check near "and down again" 0. (at down 0).z;
  Alcotest.check near "before it" 205. (at down 0).y;
  let stays = World.after 200. (climb 1 began) in
  Alcotest.check near "nobody else is told" 250. (at stays 1).y

(* A gunner at his nest shoots at whoever he sees, standing too; all ten bullets
   go to one place, and five are enough for a man of a hundred and thirty. *)
let test_nest () =
  let gunner =
    {
      (soldier 100. 150.) with
      role =
        Soldier
          {
            temper = At_sight { settles = 20 };
            leaves = false;
            weapon = Nest;
            patrol = None;
          };
    }
  in
  let began = world [ gunner; one ~name:"CONDUC" Commando 350. 150. ] in
  Alcotest.(check bool) "not at once" true (alive (World.after 20. began) 1);
  Alcotest.(check bool) "soon" false (alive (World.after 40. began) 1);
  let behind = world [ gunner; one ~name:"CONDUC" Commando 50. 150. ] in
  Alcotest.(check bool)
    "not from behind" true
    (alive (World.after 400. behind) 1)

let things world number =
  match person world number with Some { things; _ } -> things | None -> []

let snow = ("0 0 0", 2, 384)
let shallow = ("0 0 0", 1, 384)
let everywhere square = ground (List.init 12 (fun _ -> square))

(* Walks to and fro before a soldier's eyes, for so many ticks. *)
let seen_walking world =
  World.after 60. (World.go world [ 0 ] ~run:false [ place 250. 250. ])

let test_camouflage () =
  let use = "IT_CAMUFLARSE" in
  let things = [ ("COMANDO", [ use ]) ] in
  let began ?(ground = everywhere snow) angle =
    world ~ground ~things [ green_beret 250. 150.; soldier ~angle 50. 150. ]
  in
  let walks world = health (seen_walking world) 0 < 1. in
  Alcotest.(check bool) "seen, he is shot" true (walks (began 0.));
  let buried = World.after 70. (World.take (began 180.) 0 (Some use)) in
  let kept = seen_walking buried in
  Alcotest.check near "he stays where he is" 250. (at kept 0).x;
  Alcotest.check near "and as he is" 150. (at kept 0).y;
  let out = World.take buried 0 None in
  Alcotest.check near "a right click brings him out" 250.
    (at (seen_walking out) 0).y;
  let on_grass =
    World.after 70. (World.take (began ~ground:open_field 180.) 0 (Some use))
  in
  Alcotest.check near "only in snow" 250. (at (seen_walking on_grass) 0).y

(* Of two who find him there, one saw him do it. *)
let test_hidden () =
  let use = "IT_CAMUFLARSE" in
  let finds ~angle =
    let guard =
      {
        (soldier ~angle 100. 150.) with
        role =
          Soldier
            {
              temper = At_sight { settles = 20 };
              leaves = false;
              weapon = Rifle;
              patrol = None;
            };
      }
    in
    let began =
      world ~ground:(everywhere snow)
        ~things:[ ("COMANDO", [ use ]) ]
        [ green_beret 350. 150.; guard; marine 10. 290. ]
    in
    let buried = World.after 90. (World.take began 0 (Some use)) in
    health buried 0 < 1.
  in
  Alcotest.(check bool) "before his eyes it is no use" true (finds ~angle:0.);
  Alcotest.(check bool) "behind his back it is" false (finds ~angle:180.)

let test_dive () =
  let use = "IT_TRAJEBUZO" in
  let dive ground =
    let began =
      world ~ground ~things:[ ("LANCHERO", [ use ]) ] [ marine 50. 150. ]
    in
    World.after 50. (World.take began 0 (Some use))
  in
  let there = place 250. 150. in
  let under =
    World.go (dive (everywhere shallow)) [ 0 ] ~run:true ~water:there []
  in
  Alcotest.check near "he swims" 100. (at (World.after 20. under) 0).x;
  let there = World.after 100. under in
  Alcotest.check near "as far as he is told" 250. (at there 0).x;
  let out = World.take there 0 (Some use) in
  Alcotest.check near "and walks on from there" 350.
    (at (World.after 60. (World.go out [ 0 ] ~run:false [ place 350. 150. ])) 0)
      .x;
  let on_land =
    World.go (dive open_field) [ 0 ] ~run:false [ place 50. 250. ]
  in
  Alcotest.check near "only in water" 250. (at (World.after 60. on_land) 0).y

let test_first_aid () =
  let kit = "IT_BOTIQUIN" in
  let began =
    world
      ~things:[ ("CONDUC", [ kit ]) ]
      [
        one ~name:"CONDUC" Commando 50. 250.;
        green_beret 250. 150.;
        soldier 50. 150.;
      ]
  in
  (* Hit once, and then the soldier is dead. *)
  let hurt =
    World.after 20. (World.go began [ 1 ] ~run:false [ place 250. 250. ])
  in

  let hurt =
    World.after 10. (World.use (holding "IT_ARPON" hurt) 0 ~on:2 ~run:false)
  in
  let before = health hurt 1 in
  let healed =
    World.after 1. (World.use (World.take hurt 0 (Some kit)) 0 ~on:0 ~run:false)
  in
  Alcotest.check near "one who is well needs none" 1. (health healed 0);
  Alcotest.(check bool) "hurt" true (before < 1.);
  let helped =
    World.after 60. (World.use (World.take hurt 0 (Some kit)) 0 ~on:1 ~run:true)
  in
  Alcotest.check near "better by 34 of two hundred"
    (Float.min 1. (before +. (34. /. 200.)))
    (health helped 1)

let test_decoy () =
  let decoy = "IT_SEGNUELO"
  and off = "IT_ACTSENUELOOFF"
  and on = "IT_ACTSENUELOON" in
  let blind = { (soldier 250. 150.) with Mission.watch = None } in
  let began =
    world
      ~things:[ ("COMANDO", [ "IT_MANO"; decoy ]) ]
      [ green_beret 50. 50.; blind ]
  in
  let use thing world = World.take world 0 (Some thing) in
  let left = World.after 30. (use decoy began) in
  Alcotest.(check (list string))
    "its switch in his hand" [ off; "IT_MANO" ] (things left 0);
  Alcotest.check near "silent, nobody comes" 250. (at left 1).x;
  let sounds = use off left in
  Alcotest.(check (list string)) "on" [ on; "IT_MANO" ] (things sounds 0);
  let came = World.after 200. sounds in
  let there = at came 2 in
  let far world =
    let him = at world 1 in
    Float.hypot (him.x -. there.x) (him.y -. there.y)
  in
  Alcotest.(check bool) "he comes" true (far came < 30.);
  Alcotest.(check bool)
    "and stares at it" true
    (far (World.after 250. came) < 30.);
  let quiet = World.after 1500. (use on came) in
  Alcotest.check near "and goes back" 250. (at quiet 1).x;
  let taken =
    World.after 60.
      (World.use (World.after 1. (use "IT_MANO" quiet)) 0 ~on:2 ~run:false)
  in
  Alcotest.(check (list string))
    "his again" [ "IT_MANO"; decoy ] (things taken 0);
  Alcotest.(check bool) "off the ground" true (Option.is_none (person taken 2));
  let patrols =
    {
      blind with
      role =
        Soldier
          {
            temper = Patient { moves = 100; approaches = false };
            leaves = true;
            weapon = Rifle;
            patrol = Some "PATRULLA";
          };
    }
  in
  let heard =
    world
      ~things:[ ("COMANDO", [ "IT_MANO"; decoy ]) ]
      [ green_beret 50. 50.; patrols ]
    |> use decoy |> World.after 30. |> use off
  in
  let twice = World.after 800. heard in
  Alcotest.(check bool)
    "a patrol is fooled twice" true
    (Option.is_some (person twice 2));
  let shot = World.after 400. twice in
  Alcotest.(check bool)
    "and then shoots it" true
    (Option.is_none (person shot 2));
  Alcotest.(check (list string)) "with its switch" [ "IT_MANO" ] (things shot 0)

(* So far off that the bullets of a burst come down further apart than a man is
   wide: only chance brings one to him. *)
let test_far_burst () =
  let gunner =
    {
      (soldier 100. 450.) with
      role =
        Soldier
          {
            temper = Nervous 50;
            leaves = true;
            weapon = Machine_gun;
            patrol = None;
          };
    }
  in
  let ground = ground ~side:300 (List.init 12 (fun _ -> field)) in
  let walks =
    World.go
      (world ~ground [ gunner; green_beret 840. 410. ])
      [ 1 ] ~run:false
      [ place 840. 450. ]
  in
  let stands = World.after 60. walks in
  Alcotest.(check bool)
    "he is hit where he stands" true
    (health (World.after 600. stands) 1 < health stands 1)

(* A truck on its route to a barrier that is down, its guard, and a house. *)
let test_barrier () =
  let stop ?(does = []) x y = { (Walk.stop (place x y)) with does } in
  let route =
    Walk.along
      [
        stop 150. 450.;
        stop 1000. 450. ~does:[ Walk.Board "CAMION" ];
        stop 1000. 250. ~does:[ Walk.Go_in "BUNKER" ];
      ]
      Walk.Stay ~speed:5. ~from:(place 150. 450.) ~angle:0.
  in
  let laden = { (truck 150. 450.) with walk = route } in
  let driver =
    {
      (soldier 150. 450.) with
      duty = { Mission.at_large with inside = Some "CAMION" };
    }
  in
  let guard =
    {
      (soldier ~angle:90. 700. 200.) with
      job = Some (Keeper { barriers = [ "BARRERA" ]; control = None });
    }
  in
  let barrier =
    one ~name:"BARRERA"
      (Device
         {
           does =
             Barrier
               {
                 control = Some (place 650. 280.);
                 part = Some (750., 450.);
                 twin = None;
                 automatic = false;
                 volume = None;
               };
           explodes = None;
           slide = None;
         })
      650. 320.
  in
  let bunker = { (house ()) with name = "BUNKER" } in
  let began ones =
    world ~ground:wide_field (laden :: driver :: barrier :: bunker :: ones)
  in
  let x ticks ones = (at (World.after ticks (began ones)) 0).x in
  Alcotest.(check bool) "it waits" true (x 1000. [] < 700.);
  Alcotest.(check bool) "until it is lifted" true (x 1000. [ guard ] > 950.);
  let after = World.after 1000. (began [ guard ]) in
  Alcotest.(check bool)
    "and stays where he leaves it" true ((at after 0).x < 1010.);
  Alcotest.check near "the guard is back at his post" 200. (at after 4).y;
  Alcotest.(check (option bool))
    "and he is in the house" (Some true)
    (Option.map (fun (man : World.person) -> man.indoors) (person after 1))

(* {1 What the player may prefer} *)

let test_submits () =
  let far submits =
    let t =
      Arena.world
        [ Arena.green_beret 50. 150.; Arena.soldier ~angle:180. 350. 150. ]
    in
    let t =
      World.go
        (World.submitting t submits)
        [ 0 ] ~run:false
        [ Arena.place 250. 150. ]
    in
    match person (World.after 60. t) 0 with
    | Some man -> (Play.Walk.at man.one.walk).x
    | None -> Alcotest.fail "he is gone"
  in
  Alcotest.(check bool)
    "who submits stops, who does not goes on" true
    (far true < far false)

let test_sees () =
  let t =
    Arena.world
      [ Arena.green_beret 50. 50.; Arena.soldier ~angle:180. 350. 150. ]
  in
  Alcotest.(check bool)
    "before him" true
    (World.sees t 1 (Arena.place 250. 150.));
  Alcotest.(check bool)
    "not behind" false
    (World.sees t 1 (Arena.place 395. 150.))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "world"
    [
      ( "the player's men",
        [
          case "a machine gun from afar" test_far_burst;
          case "a nest" test_nest;
          case "camouflage" test_camouflage;
          case "seen at it" test_hidden;
          case "diving" test_dive;
          case "first aid" test_first_aid;
          case "a decoy" test_decoy;
          case "shoot" test_pistol;
          case "aim" test_aim;
          case "stab" test_knife;
          case "carry" test_load;
          case "cross water" test_boat;
          case "drive a truck" test_truck;
          case "run people over" test_run_over;
          case "wreck it" test_wreck;
          case "fold the dinghy" test_fold;
          case "puncture it" test_puncture;
          case "leave prints" test_prints;
          case "leave fires" test_fire;
          case "hide in a house" test_house;
          case "answer" test_said;
          case "in their own words" test_lines;
          case "safe in it" test_house_shelters;
          case "followed into it" test_house_searched;
          case "climb" test_climb;
          case "walls pointed at" test_walls_at;
          case "a wall between a pair" test_wall_between_a_pair;
          case "climbing a wall pointed at" test_climb_pointed_at;
        ] );
      ( "soldiers",
        [ case "shoot" test_shot_at; case "go to look, and back" test_round ] );
      ( "a mission",
        [
          case "has barrels" test_barrels;
          case "has a barrier" test_barrier;
          case "ends" test_end;
        ] );
      ( "preferred",
        [ case "a halt" test_submits; case "what one sees" test_sees ] );
    ]
