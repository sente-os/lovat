module Mind = Play.Mind

let place x y = { Formats.Place.x; y; z = 0. }
let origin = place 0. 0.

let quiet =
  {
    Mind.at = origin;
    seen = [];
    heard = None;
    decoy = false;
    body = None;
    print = None;
    hurt = false;
    way = `Going;
  }

let man ?(who = 1) ?(wanted = false) ?(moved = 0.) x =
  { Mind.who; at = place x 0.; moved; wanted }

let sees men = { quiet with seen = men }

(* For that many ticks: him then, and what he did at which, from 1. *)
let lives ticks senses mind =
  let rec go n mind did =
    if n > ticks then (mind, List.rev did)
    else
      let mind, acts = Mind.tick ~random:0 senses mind in
      go (n + 1) mind
        (List.rev_append (List.map (fun act -> (n, act)) acts) did)
  in
  go 1 mind []

let shots did =
  List.filter_map (function n, Mind.Fire_at _ -> Some n | _, _ -> None) did

let shouts did =
  List.filter_map
    (function
      | n, Mind.Shout Halt -> Some (n, "halt")
      | n, Shout Who_goes_there -> Some (n, "who goes there")
      | n, Shout Body_found -> Some (n, "body")
      | n, Shout Alarm -> Some (n, "alarm")
      | _, _ -> None)
    did

let ran did =
  List.filter_map
    (function n, Mind.Run_to to_ -> Some (n, to_.x) | _, _ -> None)
    did

let faced did =
  List.filter_map (function n, Mind.Face a -> Some (n, a) | _, _ -> None) did

let near = Alcotest.float 0.001
let ticks = Alcotest.(list int)
let said = Alcotest.(list (pair int string))
let lone ?(leaves = true) () = Mind.make (Nervous 50) ~leaves

let test_still () =
  let mind, did = lives 2000 (sees [ man 200. ]) (lone ()) in
  Alcotest.(check ticks) "held, never shot" [] (shots did);
  Alcotest.(check (option int)) "at gunpoint" (Some 1) (Mind.aiming_at mind);
  Alcotest.(check said) "told once" [ (1, "halt") ] (shouts did)

let test_walking () =
  let _, did = lives 60 (sees [ man ~moved:2.5 200. ]) (lone ()) in
  (* 11 a tick, so he would from the fifth, but turns for five first. *)
  Alcotest.(check ticks)
    "then every 15" [ 6; 21; 36; 51 ]
    (List.filteri (fun i _ -> i < 4) (shots did))

let test_at_once () =
  let first senses =
    match shots (snd (lives 20 senses (lone ()))) with
    | first :: _ -> Some first
    | [] -> None
  in
  let check what senses =
    Alcotest.(check (option int)) what (Some 6) (first senses)
  in
  check "one too near" (sees [ man 49. ]);
  check "one shot at before" (sees [ man ~wanted:true 300. ]);
  check "one who hit him" { (sees [ man 300. ]) with hurt = true };
  check "one who runs" (sees [ man ~moved:5. 300. ])

let test_lost () =
  let after ~leaves =
    let mind, _ = lives 10 (sees [ man 200. ]) (lone ~leaves ()) in
    lives 1 quiet mind
  in
  let mind, did = after ~leaves:true in
  Alcotest.(check said) "he asks" [ (1, "who goes there") ] (shouts did);
  Alcotest.(check (list (pair int (float 0.))))
    "and runs there"
    [ (1, 200.) ]
    (ran did);
  let mind, did = lives 120 { quiet with way = `There } mind in
  Alcotest.(check (list (pair int (float 0.))))
    "looks to four sides"
    [ (1, 0.); (31, 90.); (61, 180.); (91, 270.) ]
    (faced did);
  Alcotest.(check bool) "not yet back" false (Mind.calm mind);
  let mind, did = lives 2 { quiet with way = `There } mind in
  Alcotest.(check bool)
    "goes back" true
    (List.exists (function _, Mind.Resume -> true | _, _ -> false) did);
  Alcotest.(check bool) "and on with his round" true (Mind.calm mind);
  let mind, did = after ~leaves:false in
  Alcotest.(check (list (pair int (float 0.)))) "another stays" [] (ran did);
  let mind, _ = lives 99 quiet mind in
  Alcotest.(check bool) "and looks a while" false (Mind.calm mind)

let test_sounds () =
  let heard = { quiet with heard = Some (place 0. 80.) } in
  let _, did = lives 40 heard (lone ()) in
  Alcotest.(check ticks)
    "one in 15 ticks" [ 1; 16; 31 ]
    (List.map fst (ran did));
  let _, did = lives 5 heard (lone ~leaves:false ()) in
  Alcotest.(check (list (pair int (float 0.001))))
    "or looks that way"
    [ (1, 90.) ]
    (faced did);
  let mind, _ = lives 10 (sees [ man 200. ]) (lone ()) in
  let _, did =
    lives 10 { (sees [ man 200. ]) with heard = Some (place 0. 80.) } mind
  in
  Alcotest.(check ticks) "not from one at gunpoint" [] (List.map fst (ran did))

let test_body () =
  let found = { quiet with body = Some (place 90. 0.) } in
  let mind, did = lives 1 found (lone ()) in
  Alcotest.(check said) "he says so" [ (1, "body") ] (shouts did);
  let mind, did = lives 130 { found with way = `There } mind in
  Alcotest.(check said) "then the alarm, once" [ (121, "alarm") ] (shouts did);
  Alcotest.(check bool) "back, though he sees it" true (Mind.calm mind);
  let _, did = lives 200 (sees [ man 200. ]) mind in
  Alcotest.(check bool)
    "and from then on shoots one who stands still" true
    (not (List.is_empty (shots did)))

let test_patrol () =
  let patrol approaches =
    Mind.make (Patient { moves = 100; approaches }) ~leaves:true
  in
  let first mind men =
    match shots (snd (lives 300 (sees men) mind)) with
    | first :: _ -> Some first
    | [] -> None
  in
  Alcotest.(check (option int))
    "after five seconds of moving" (Some 100)
    (first (patrol false) [ man ~moved:2.5 200. ]);
  Alcotest.(check (option int))
    "never, at one who stands" None
    (first (patrol false) [ man 20. ]);
  Alcotest.(check (option int))
    "at once, with no patience" (Some 6)
    (first
       (Mind.make (Patient { moves = 0; approaches = false }) ~leaves:true)
       [ man 200. ]);
  let _, did = lives 10 (sees [ man 200. ]) (patrol true) in
  Alcotest.(check bool)
    "the corporal walks up" true
    (List.exists (function _, Mind.Walk_to _ -> true | _, _ -> false) did);
  Alcotest.(check (option int))
    "and shoots there" (Some 6)
    (first (patrol true) [ man 20. ])

(* He goes 50 on from it, or only looks that way; a newer one draws him on, and a
   sound more than either. *)
let test_decoys () =
  let there =
    { quiet with heard = Some (place 80. 0.); decoy = true; way = `There }
  in
  let shoots temper =
    let _, did = lives 2000 there (Mind.make temper ~leaves:true) in
    List.filter_map
      (function n, Mind.Shoot_decoy _ -> Some n | _, _ -> None)
      did
  in
  Alcotest.(check int)
    "one alone never shoots it" 0
    (List.length (shoots (Nervous 50)));
  match shoots (Patient { moves = 100; approaches = false }) with
  | first :: _ ->
      Alcotest.(check bool)
        "a patrol does once it has stared twice" true
        (first > 800 && first < 900)
  | [] -> Alcotest.fail "never shot"

let test_prints () =
  let at x = { quiet with print = Some (place x 0., 0.); way = `Going } in
  let walks (_, did) =
    List.filter_map
      (function _, Mind.Walk_to to_ -> Some to_.x | _, _ -> None)
      did
  in
  let first = Mind.tick ~random:0 (at 100.) (lone ()) in
  Alcotest.(check (list near))
    "on from it" [ 150. ]
    (walks (lives 1 (at 100.) (lone ())));
  Alcotest.(check (list near))
    "and from a newer" [ 190. ]
    (walks (lives 1 (at 140.) (fst first)));
  Alcotest.(check (list (pair int near)))
    "from his post he looks"
    [ (1, 0.) ]
    (faced (snd (lives 1 (at 100.) (lone ~leaves:false ()))));
  let heard = { (at 140.) with heard = Some (place 0. 300.) } in
  Alcotest.(check (list (pair int near)))
    "a sound draws him more"
    [ (1, 0.) ]
    (ran (snd (lives 1 heard (fst first))))

let test_at_sight () =
  let gunner = Mind.make (At_sight { settles = 20 }) ~leaves:false in
  let _, did = lives 62 (sees [ man 200. ]) gunner in
  Alcotest.(check said) "he shouts once" [ (1, "halt") ] (shouts did);
  Alcotest.(check ticks) "then shoots on" [ 20; 40; 60 ] (shots did)

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "mind"
    [
      ( "a lone soldier",
        [
          case "a gunner" test_at_sight;
          case "decoys" test_decoys;
          case "holds one who stands still" test_still;
          case "shoots one who walks" test_walking;
          case "shoots at once" test_at_once;
          case "looks for one he lost" test_lost;
          case "hears" test_sounds;
          case "finds a comrade dead" test_body;
          case "follows footprints" test_prints;
        ] );
      ("a patrol", [ case "has patience" test_patrol ]);
    ]
