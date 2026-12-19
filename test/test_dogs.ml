module Dogs = Play.Dogs
module State = Play.State
module Walk = Play.Walk

let place = Arena.place
let found = Arena.found

(* He is 0, whom he sees 1, and his master 2. *)
let dog ?(master = Some "AMO") ?(barks = false) ?(angle = 0.) x y =
  Arena.one ~angle
    ~watch:(Play.Watch.make { Play.Watch.usual with sweep = 0. } ~name:"dog")
    (Dog { master; barks })
    x y

let master x y =
  Arena.one ~name:"AMO"
    (Soldier
       { temper = Nervous 50; leaves = false; weapon = Nothing; patrol = None })
    x y

let make ?(ground = Arena.open_field) ones =
  State.make ground ~objectives:[] ones

(* A tick of him alone, and his legs. *)
let tick ?(noises = []) (t : State.t) =
  let t = { t with clock = t.clock + 1 } in
  let t = Dogs.on noises t 0 (found t 0) in
  State.change t 0 (fun body ->
      {
        body with
        rest = Int.max 0 (body.rest - 1);
        man = { body.man with walk = Walk.after 1. body.man.walk };
      })

let at t n = State.place (found t n)
let harm t n = (found t n).State.full - (found t n).State.life
let apart t a b = State.distance (at t a) (at t b)

let barks (t : State.t) =
  List.exists (fun (cue : State.cue) -> String.equal cue.sound "LADRIDO") t.cues

let test_guards () =
  let t =
    Arena.ticks 60 tick
      (make [ dog 60. 150.; Arena.green_beret 350. 150.; master 50. 150. ])
  in
  Alcotest.(check bool)
    "he stands between them, a hundred from his master" true
    (Float.abs (apart t 0 2 -. 100.) <= 20. && apart t 0 1 < 220.);
  Alcotest.(check int) "and does not bite" 0 (harm t 1);
  Alcotest.(check bool) "but barks" true (barks t);
  Alcotest.(check bool)
    "which a soldier hears, and as no shot" true
    (List.exists (fun (noise : State.noise) -> not noise.danger) t.noises
    && not (List.exists (fun (noise : State.noise) -> noise.danger) t.noises))

let test_bites () =
  let t = make [ dog 50. 150.; Arena.green_beret 250. 150. ] in
  let near = Arena.ticks 25 tick t in
  Alcotest.(check int) "not before he is there" 0 (harm near 1);
  let rec until_bitten left t =
    if left = 0 then Alcotest.fail "he never bites"
    else if harm t 1 > 0 then t
    else until_bitten (left - 1) (tick t)
  in
  let bitten = until_bitten 40 near in
  Alcotest.(check int) "a bite is 25" 25 (harm bitten 1);
  let past = Arena.ticks 20 tick bitten in
  Alcotest.(check int) "he has to come round first" 25 (harm past 1);
  Alcotest.(check bool) "from beyond him" true ((at past 0).x > 300.)

let test_leaps () =
  let gone ~far =
    let t = make [ dog 50. 150.; Arena.green_beret (50. +. far) 150. ] in
    let before = Arena.ticks 2 tick t in
    State.distance (at before 0) (at (tick before) 0)
  in
  Alcotest.check Arena.near "he runs at 5" 5. (gone ~far:300.);
  Alcotest.check Arena.near "and leaps at 7 from 85" 7. (gone ~far:80.)

(* On one run at somebody who stands still. *)
let test_changes_pace () =
  let steps ground =
    let t = make ~ground [ dog 50. 150.; Arena.green_beret 350. 150. ] in
    let rec go left (t : State.t) steps =
      if left = 0 then steps
      else
        let next = tick t in
        let step = State.distance (at t 0) (at next 0) in
        go (left - 1) next ((apart t 0 1, step) :: steps)
    in
    go 70 t []
  in
  let pace steps ~from ~to_ =
    List.filter_map
      (fun (far, step) -> if far < from && far > to_ then Some step else None)
      steps
  in
  let all what expected steps =
    Alcotest.(check bool) (what ^ ", somewhere") false (List.is_empty steps);
    List.iter (Alcotest.check Arena.near what expected) steps
  in
  let dry = steps Arena.open_field in
  all "he runs" 5. (pace dry ~from:290. ~to_:90.);
  all "and leaps at the end" 7. (pace dry ~from:80. ~to_:40.);
  let pond =
    Arena.ground
      (List.init 12 (fun n -> ("0 0 0", (if n mod 4 = 1 then 1 else 0), 384)))
  in
  let wet = steps pond in
  all "he slows down in water" 2.5 (pace wet ~from:240. ~to_:180.);
  all "before it he does not" 5. (pace wet ~from:290. ~to_:255.)

(* What rouses him, though his master lives. *)
let test_roused () =
  let t = make [ dog 60. 150.; Arena.green_beret 250. 150.; master 50. 150. ] in
  let attacks t = harm (Arena.ticks 80 tick t) 1 > 0 in
  Alcotest.(check bool) "let be" false (attacks t);
  Alcotest.(check bool)
    "once he is hit" true
    (attacks (State.change t 0 (fun body -> { body with hurt = true })));
  let heard ~danger ~radius =
    {
      State.place = place 60. 250.;
      radius;
      by = 1;
      decoy = false;
      danger;
      blast = false;
    }
  in
  List.iter
    (fun (what, noise, expected) ->
      Alcotest.(check bool) what expected (attacks (tick ~noises:[ noise ] t)))
    [
      ("by a shot", heard ~danger:true ~radius:300., true);
      ("not by one far off", heard ~danger:true ~radius:50., false);
      ("nor by a call", heard ~danger:false ~radius:300., false);
    ];
  Alcotest.(check bool)
    "once his master is dead" true
    (attacks (State.change t 2 (fun body -> { body with dead = true })))

let test_only_barks () =
  let t =
    make [ dog ~master:None ~barks:true 50. 150.; Arena.marine 100. 190. ]
  in
  let t = Arena.ticks 60 tick t in
  Alcotest.check Arena.near "he stays where he is" 50. (at t 0).x;
  Alcotest.(check (float 1.))
    "turned to whom he sees"
    (State.facing (place 50. 150.) (place 100. 190.))
    (Walk.angle (found t 0).man.walk);
  Alcotest.(check bool) "he barks" true (barks t);
  Alcotest.(check int) "and never bites" 0 (harm t 1)

let test_heel () =
  let t = make [ dog 50. 150.; Arena.green_beret 10. 290.; master 350. 150. ] in
  let t = State.change t 1 (fun body -> { body with gone = true }) in
  let t = Arena.ticks 200 tick t in
  Alcotest.(check bool)
    "he goes to his master and stays by him" true
    (apart t 0 2 < 60.)

let test_gives_up () =
  let t = make [ dog ~master:None 50. 150.; Arena.green_beret 350. 150. ] in
  let chases = Arena.ticks 10 tick t in
  let gone = State.change chases 1 (fun body -> { body with gone = true }) in
  Alcotest.(check bool)
    "he is after nobody ten ticks later" true
    ((found (Arena.ticks 12 tick gone) 0).busy_for = 0)

(* Whom he lets be. *)
let test_spares () =
  let t = make [ dog ~master:None 50. 150.; Arena.green_beret 200. 150. ] in
  List.iter
    (fun (what, change) ->
      let t = Arena.ticks 60 tick (State.change t 1 change) in
      Alcotest.(check int) what 0 (harm t 1))
    [
      ( "one in a house",
        fun body ->
          {
            body with
            State.indoors = Some { house = 9; spent = 0; out = None };
          } );
      ("one in a vehicle", fun body -> { body with rides = Some (9, 0) });
      ("a prisoner", fun body -> { body with captive = true });
      ( "one under water",
        fun body ->
          {
            body with
            cover = Some { under = `Water; since = 50; hidden = true };
          } );
    ]

(* At half the pace where there is water under him. *)
let test_water () =
  let shallows = Arena.ground (List.init 12 (fun _ -> ("0 0 0", 1, 384))) in
  let t = make ~ground:shallows [ dog 50. 150.; Arena.green_beret 350. 150. ] in
  let before = Arena.ticks 2 tick t in
  Alcotest.check Arena.near "2.5 a tick" 2.5
    (State.distance (at before 0) (at (tick before) 0))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "dogs"
    [
      ( "with a master",
        [
          case "he guards" test_guards;
          case "he is roused" test_roused;
          case "he keeps to him" test_heel;
        ] );
      ( "after somebody",
        [
          case "he bites" test_bites;
          case "his pace" test_leaps;
          case "in water" test_water;
          case "changes it on the way" test_changes_pace;
          case "he gives up" test_gives_up;
          case "he lets be" test_spares;
        ] );
      ("that only bark", [ case "stay" test_only_barks ]);
    ]
