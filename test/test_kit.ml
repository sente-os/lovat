module Mission = Play.Mission
module World = Play.World
module Walk = Play.Walk

let place = Arena.place
let one = Arena.one
let soldier = Arena.soldier
let station = Arena.station
let world = Arena.world
let person = Arena.person
let health = Arena.health
let alive = Arena.alive
let at = Arena.at
let heard = Arena.heard
let near = Arena.near
let holding = Arena.holding
let thing ?(holds = []) role x y = { (one (Thing role) x y) with holds }
let time_bomb = thing (Bomb { fuse = Some 200 }) 0. 0.
let remote_bomb = thing (Bomb { fuse = None }) 0. 0.

let has world number thing =
  match person world number with
  | Some { things; _ } -> List.exists (String.equal thing) things
  | None -> false

(* Whether anything blows up in so many ticks. *)
let rec goes_off world ticks =
  ticks > 0
  &&
  let world = World.after 1. world in
  List.exists (String.equal "EXPLO1") (heard world) || goes_off world (ticks - 1)

(* {1 The sapper} *)

let sapper ?(holds = []) x y = { (one ~name:"ARTIFIC" Commando x y) with holds }

let his =
  [
    ( "ARTIFIC",
      [
        "IT_BOMBATIEMPO";
        "IT_CARTUCHO";
        "IT_ACTIVADOR";
        "IT_CEPO";
        "IT_GRANADA";
        "IT_MANO";
      ] );
  ]

let sappers = world ~things:his

let test_time_bomb () =
  let began =
    sappers [ sapper ~holds:[ time_bomb ] 50. 150.; station 150. 150. ]
  in
  Alcotest.(check bool) "in his knapsack" true (has began 0 "IT_BOMBATIEMPO");
  let laid = World.after 20. (World.take began 0 (Some "IT_BOMBATIEMPO")) in
  Alcotest.(check bool) "laid" false (has laid 0 "IT_BOMBATIEMPO");
  Alcotest.(check int) "there" 3 (List.length (World.people laid));
  let away = World.go laid [ 0 ] ~run:true [ place 380. 280. ] in
  Alcotest.(check bool) "not yet" false (goes_off away 190);
  Alcotest.(check bool)
    "the station is gone" true
    (Option.is_none (person (World.after 260. away) 1));
  let lifted =
    World.after 60. (World.use (holding "IT_MANO" laid) 0 ~on:2 ~run:false)
  in
  Alcotest.(check bool) "lifted" true (has lifted 0 "IT_BOMBATIEMPO");
  Alcotest.(check bool) "and quiet" false (goes_off lifted 300)

let test_remote_bomb () =
  let began = sappers [ sapper ~holds:[ remote_bomb; remote_bomb ] 50. 150. ] in
  Alcotest.(check bool) "nothing to set off" false (has began 0 "IT_ACTIVADOR");
  let lay world = World.after 20. (World.take world 0 (Some "IT_CARTUCHO")) in
  let off world x =
    World.after 100. (World.go world [ 0 ] ~run:true [ place x 280. ])
  in
  let both = off (lay (off (lay began) 380.)) 50. in
  Alcotest.(check bool) "they wait" false (goes_off both 300);
  let first = World.after 3. (World.take both 0 (Some "IT_ACTIVADOR")) in
  Alcotest.(check int) "one is gone" 2 (List.length (World.people first));
  Alcotest.(check bool) "one is left" true (has first 0 "IT_ACTIVADOR")

let test_trap () =
  let began = sappers [ sapper ~holds:[ thing Trap 0. 0. ] 50. 150. ] in
  let laid = World.after 20. (World.take began 0 (Some "IT_CEPO")) in
  let trap = at laid 1 in
  let across =
    World.after 100. (World.go laid [ 0 ] ~run:false [ place 150. 150. ])
  in
  Alcotest.(check bool) "it spares him" true (alive across 0);
  let from = place 50. 250. in
  let walk =
    Walk.along
      [ { at = trap; wait = 0.; angle = None } ]
      Stay ~speed:2. ~from ~angle:0.
  in
  let blind = { (soldier 50. 250.) with watch = None; walk } in
  let trodden = World.after 100. (world [ blind; thing Trap trap.x trap.y ]) in
  Alcotest.(check bool) "but no soldier" false (alive trodden 0)

let test_grenade () =
  let began =
    sappers
      [
        { (sapper 50. 150.) with rounds = [ ("IT_GRANADA", 1) ] };
        { (soldier 250. 150.) with watch = None };
      ]
  in
  let held = holding "IT_GRANADA" began in
  let gets_there expected at =
    Alcotest.(check bool)
      "gets there" expected
      (match World.throws held 0 ~at with
      | Some `Yes -> true
      | Some `No | None -> false)
  in
  gets_there true (place 340. 150.);
  gets_there false (place 350. 150.);
  let thrown = World.throw held 0 ~at:(place 280. 150.) in
  Alcotest.(check bool) "thrown" true (alive (World.after 10. thrown) 1);
  let burst = World.after 14. thrown in
  Alcotest.(check bool) "dead" false (alive burst 1);
  Alcotest.(check bool) "his last" false (has burst 0 "IT_GRANADA")

(* {1 The sniper} *)

let test_rifle () =
  let sniper =
    {
      (one ~name:"FRANCOT" Commando 10. 150.) with
      rounds = [ ("IT_MIRILLA", 2) ];
    }
  in
  let box = Mission.Box (Rounds { weapon = "IT_MIRILLA"; count = 3 }) in
  let began =
    world
      ~things:[ ("FRANCOT", [ "IT_MIRILLA" ]) ]
      [
        sniper;
        soldier 390. 150.;
        soldier 390. 250.;
        soldier 390. 50.;
        thing box 100. 150.;
      ]
  in
  let shot world n =
    World.after 20. (World.use (holding "IT_MIRILLA" world) 0 ~on:n ~run:false)
  in
  let one = shot began 1 in
  Alcotest.(check bool) "dead of one" false (alive one 1);
  Alcotest.check near "unheard" 390. (at one 2).x;
  let two = shot one 2 in
  Alcotest.(check bool) "none left" false (has two 0 "IT_MIRILLA");
  Alcotest.(check bool) "so the third lives" true (alive (shot two 3) 3);
  Alcotest.(check bool) "a box for him" true (World.offers two 0 ~from:4);
  let filled = World.after 100. (World.collect two 0 ~from:4 ~run:false) in
  Alcotest.(check (list (pair string int)))
    "three more"
    [ ("IT_MIRILLA", 3) ]
    (match person filled 0 with Some { counts; _ } -> counts | None -> []);
  Alcotest.(check bool) "once only" false (World.offers filled 0 ~from:4)

(* {1 The spy} *)

let spy ?(begins = true) x y =
  {
    (one ~name:"ESPIA" Commando x y) with
    disguise = Some { look = "ESPIAA"; begins };
    animation = "ESPIA";
  }

let spies =
  world
    ~things:
      [
        ( "ESPIA",
          [ "IT_UNIFORME"; "IT_INSIGNIA"; "IT_JERINGUILLALETAL"; "IT_CUCHILLO" ]
        );
      ]

let look world =
  match person world 0 with Some { one; _ } -> one.animation | None -> ""

let test_uniform () =
  let walks began =
    World.after 60. (World.go began [ 0 ] ~run:false [ place 250. 250. ])
  in
  let past = walks (spies [ spy 350. 150.; soldier 50. 150. ]) in
  Alcotest.(check string) "he is seen, so not yet" "ESPIA" (look past);
  let past = walks (spies [ spy 250. 150.; soldier ~angle:180. 50. 150. ]) in
  Alcotest.(check string) "in uniform" "ESPIAA" (look past);
  let alone = spies [ spy ~begins:false 50. 50.; thing Uniform 50. 250. ] in
  let dressed = World.after 120. (World.collect alone 0 ~from:1 ~run:false) in
  Alcotest.(check string) "put on" "ESPIAA" (look dressed);
  Alcotest.(check bool)
    "and gone from there" true
    (Option.is_none (person dressed 1))

let test_seen () =
  (* He dresses behind the soldier, and goes before him. *)
  let began = spies [ spy 20. 150.; soldier 100. 150. ] in
  let seen =
    World.after 200. (World.go began [ 0 ] ~run:false [ place 300. 150. ])
  in
  Alcotest.check near "he is let be" 1. (health seen 0);
  Alcotest.(check string) "an officer" "ESPIAA" (look seen);
  let armed = World.after 10. (World.take seen 0 (Some "IT_CUCHILLO")) in
  Alcotest.(check string) "but for his knife" "ESPIA" (look armed)

let test_insignia () =
  let stop x = { Walk.at = place x 150.; wait = 0.; angle = None } in
  let walk =
    Walk.along
      [ stop 50.; stop 350. ]
      Round ~speed:1. ~from:(place 50. 150.) ~angle:0.
  in
  let began = spies [ spy 100. 30.; { (soldier 50. 150.) with walk } ] in
  let sent =
    World.after 150.
      (World.use (holding "IT_INSIGNIA" began) 0 ~on:1 ~run:false)
  in
  let stood = (at sent 1).x in
  let later = World.after 200. sent in
  Alcotest.check near "he stands there" stood (at later 1).x;
  let left = World.after 100. (World.take later 0 None) in
  Alcotest.(check bool)
    "for as long as he is talked to" true
    (Float.abs ((at left 1).x -. stood) > 20.)

let test_syringe () =
  let began = spies [ spy 50. 150.; soldier 150. 150. ] in
  let done_ =
    World.after 100.
      (World.use (holding "IT_JERINGUILLALETAL" began) 0 ~on:1 ~run:false)
  in
  Alcotest.(check bool) "dead" false (alive done_ 1);
  Alcotest.(check string) "unseen" "ESPIAA" (look done_)

let () =
  let case name test = Alcotest.test_case name `Quick test in
  Alcotest.run "kit"
    [
      ( "the sapper's",
        [
          case "a bomb with a clock" test_time_bomb;
          case "bombs set off from afar" test_remote_bomb;
          case "a trap" test_trap;
          case "a grenade" test_grenade;
        ] );
      ("the sniper's", [ case "his rifle" test_rifle ]);
      ( "the spy's",
        [
          case "a uniform" test_uniform;
          case "seen in it" test_seen;
          case "his insignia" test_insignia;
          case "his syringe" test_syringe;
        ] );
    ]
