module Form = Play.Form
module Keep = Play.Keep
module Kept = Play.Kept
module State = Play.State
module World = Play.World

let place = Arena.place

(* {1 What is written} *)

let test_words () =
  let names = [ ""; "a"; "two words"; "(50%)"; "line\nline"; "%"; "%20" ] in
  let form = Form.list Form.word in
  Alcotest.(check (option (list string)))
    "any word is read again" (Some names)
    (Option.bind (Form.of_string (Form.to_string (form.write names))) form.read)

let test_numbers () =
  let numbers = [ 0.1; -1. /. 3.; Float.infinity; 1e-300 ] in
  let form = Form.list Form.float in
  Alcotest.(check (option (list (float 0.))))
    "to the last bit" (Some numbers)
    (Option.bind
       (Form.of_string (Form.to_string (form.write numbers)))
       form.read)

let test_damaged () =
  List.iter
    (fun text ->
      Alcotest.(check bool) text true (Option.is_none (Form.of_string text)))
    [ ""; "("; ")"; "(a))"; "a b"; "(a %4)"; "((a)" ]

type pet = { name : string; legs : int }

let pet parts = Form.whole ~usual:{ name = ""; legs = 4 } parts

let name =
  Form.part "name" Form.word
    (fun pet -> pet.name)
    (fun name pet -> { pet with name })

let legs =
  Form.part "legs" Form.int
    (fun pet -> pet.legs)
    (fun legs pet -> { pet with legs })

let test_versions () =
  let hen = { name = "hen"; legs = 2 } in
  let written = (pet [ name; legs ]).write hen in
  let is what expected found =
    Alcotest.(check (option (pair string int)))
      what (Some expected)
      (Option.map (fun pet -> (pet.name, pet.legs)) found)
  in
  is "as it was" ("hen", 2) ((pet [ name; legs ]).read written);
  is "without a part that is gone" ("hen", 4) ((pet [ name ]).read written);
  is "or that was not there yet" ("hen", 4)
    ((pet [ name; legs ]).read ((pet [ name ]).write hen))

(* {1 A mission} *)

(* Compared by what it does from there on, and by how it is written. *)
let goes_on what ~from t =
  let text t = Form.to_string (World.write t ~from) in
  match Option.bind (Form.of_string (text t)) (World.read ~from) with
  | None -> Alcotest.fail (what ^ " can't be read")
  | Some again ->
      Alcotest.(check string) what (text t) (text again);
      Alcotest.(check string)
        (what ^ ", and later")
        (text (World.after 300. t))
        (text (World.after 300. again))

let test_mission () =
  let from =
    Arena.world
      [
        Arena.green_beret 50. 150.;
        Arena.soldier 250. 150.;
        Arena.soldier ~angle:180. 350. 250.;
        Arena.barrel 150. 50.;
      ]
      ~things:[ ("COMANDO", [ "IT_PISTOLA"; "IT_SEGNUELO" ]) ]
  in
  goes_on "at its beginning" ~from from;
  let walks = World.go from [ 0 ] ~run:true [ place 150. 250. ] in
  goes_on "on the way" ~from (World.after 7.5 walks);
  let shoots =
    World.use (World.after 10. (World.take from 0 (Some "IT_PISTOLA")))
  in
  let shot = World.after 10. (shoots 0 ~on:1 ~run:false) in
  goes_on "under fire" ~from shot;
  goes_on "once someone is dead" ~from
    (World.after 200. (World.use shot 0 ~on:1 ~run:false));
  let put_down = World.after 60. (World.take from 0 (Some "IT_SEGNUELO")) in
  Alcotest.(check int)
    "a decoy is there" 5
    (List.length (World.people put_down));
  goes_on "with a decoy" ~from put_down

(* {2 All that can change}

   Every field of the records is named here, and none is as it begins: one that
   is added later has to be thought of, and one that is not kept is seen. *)

module Walk = Play.Walk

let up x y z = { (place x y) with z }

let walk =
  Walk.along
    ~lead:[ place 30. 40. ]
    [
      {
        Walk.at = place 100. 120.;
        wait = 12.;
        angle = Some 45.;
        speed = Some 3.;
        does = [ Send "RALA"; Board "MOTO"; Go_in "CASA" ];
      };
      Walk.stop (up 200. 120. 8.);
    ]
    Back ~speed:2.5 ~from:(place 10. 20.) ~angle:33.

let route =
  {
    Play.Route.called = "CHUI";
    stops = [ Walk.stop (place 70. 80.) ];
    ending = Leave;
    speed = 4.;
  }

let changed (first : State.body) =
  {
    State.man = { first.man with walk; gait = Crawling; animation = "ESPIAA" };
    like = Some 1;
    life = 61;
    full = first.full;
    dead = true;
    gone = true;
    carried = true;
    packed_by = Some 2;
    folds = Some (7, 2);
    mind = first.mind;
    round = Some (Walk.after 5. walk);
    bound = Some (place 61. 62.);
    blocked = true;
    held = Some "IT_PISTOLA";
    carries = Some 3;
    errand = Some (Stab, 4, true);
    doing = Some { name = "MUERTE1"; since = 1.5; lasts = 9.; again = true };
    deed = Some (6, Lays (5, place 11. 12.));
    rest = 8;
    rounds = [ ("IT_MIRILLA", 4); ("TORPEDO", 1) ];
    owns = [ "IT_CUERDA" ];
    ticks = Some 19;
    laid = Some 1234;
    set = false;
    uniform = Wanted;
    plain = "ESPIA";
    listens = Some (9, 10);
    burst =
      Some
        {
          aim = place 13. 14.;
          shots = 11;
          left = 5;
          arc = 7.5;
          every = 2;
          damage = 30;
        };
    wanted = true;
    hurt = true;
    fuse = true;
    burns = Some 15;
    rides = Some (16, 3);
    legs =
      [
        On_foot [ place 17. 18. ];
        Climb { foot = place 19. 20.; top = up 21. 22. 90.; up = true };
      ];
    climbs =
      Some { foot = place 23. 24.; top = up 25. 26. 70.; up = true; gone = 33. };
    hurries = true;
    stuck = 27;
    before = place 28. 29.;
    things = [ "IT_CEPO"; "IT_CEPO" ];
    uses = 3;
    cover = Some { under = `Water; since = 31; hidden = true };
    sounds = true;
    indoors =
      Some
        {
          house = 32;
          spent = 34;
          out = Some { places = [ place 35. 36. ]; run = true; told = 37 };
        };
    follows = Some 38;
    door = 39;
    unused = 40;
    trod = place 41. 42.;
    noticed = [ (43, 44) ];
    drives = Some (Walk.after 50. walk);
    way = "HGDE";
    calls = Some (45, Some route);
    reserve = 46;
    captive = true;
    pace = 4.75;
    gun = 48.;
    aims = Some { spot = place 49. 50.; whom = Some 51 };
    on = true;
    wants = true;
    moves = 52;
    rings = 53;
    busy_for = 54;
    temper = 55;
  }

let trip =
  {
    State.line =
      {
        Play.Mission.at = (0., 0.);
        called = "TRP1";
        whom = [];
        event = "ELEC";
        one_way = false;
        its_own = true;
      };
    ends = None;
    armed = true;
  }

(* What is not kept is of the mission as it begins, or of one moment. *)
let all_changed (first : State.t) =
  let blast x since : State.blast = { at = place x 5.; since } in
  {
    State.mission = first.mission;
    submits = first.submits;
    objectives = first.objectives;
    verdict = Some { outcome = Won; why = "" };
    coming = Some (3, { outcome = Lost; why = "ALMU" });
    leaving = Some 4;
    fired = [ "rule 1"; "the general" ];
    news =
      [
        Event { name = "RALA"; to_ = Some 5 };
        Event { name = "RPER"; to_ = None };
        Blown "RADIO";
        Gone "ARCO";
        Boarded "TANQUE";
      ];
    later = [ (6, "HUDE") ];
    trips = [ { trip with armed = false } ];
    siren = Some 7;
    sinks = Some ([ "PROABISMARK" ], 8);
    honks = [ 9 ];
    harmed = 10;
    belt = -0.5;
    belt_aim = -3.;
    ground = Play.Ground.opened first.ground (place 150. 150.) ~open_:false;
    bodies = State.People.map changed first.bodies;
    part = 0.25;
    clock = 1300;
    noises =
      [
        {
          place = place 11. 12.;
          radius = 300.;
          by = 13;
          decoy = true;
          danger = true;
          blast = true;
        };
      ];
    cues = first.cues;
    heard = first.heard;
    says = first.says;
    said = first.said;
    blasts = [ blast 14. 2. ];
    flames = [ blast 15. 3. ];
    torpedoes = [ { at = place 16. 17.; angle = 18.; by = 19; left = 20. } ];
    craters = [ place 21. 22. ];
    prints = [ { foot = place 23. 24.; way = 25.; age = 26. } ];
    tracks =
      [ { whose = 27; spot = place 28. 29.; points = 30.; left_at = 31 } ];
  }

(* Two values that print alike are alike: there is no function in them. *)
let same what ~text expected found =
  Alcotest.(check bool) what true (String.equal (text expected) (text found))

let text_of value = Marshal.to_string value [ No_sharing ]

let test_everything () =
  let first =
    {
      (State.make Arena.open_field ~objectives:[ "RADIO" ]
         [ Arena.green_beret 50. 150.; Arena.soldier 250. 150. ])
      with
      trips = [ trip ];
    }
  in
  let t = all_changed first in
  match
    Option.bind
      (Form.of_string (Form.to_string (Keep.write t ~from:first)))
      (Keep.read ~from:first)
  with
  | None -> Alcotest.fail "it can't be read"
  | Some again ->
      let people (t : State.t) = State.People.bindings t.bodies in
      List.iter2
        (fun (n, body) (_, other) ->
          same (Printf.sprintf "all of number %d" n) ~text:text_of body other)
        (people t) (people again);
      (* The ground is not for comparing, but by what one can do on it. *)
      let rest (t : State.t) =
        { t with ground = first.ground; bodies = State.People.empty }
      in
      let of_rest (t : State.t) =
        text_of
          ( (t.verdict, t.coming, t.leaving, t.fired, t.news, t.later, t.trips),
            (t.siren, t.sinks, t.honks, t.harmed, t.belt, t.belt_aim, t.part),
            (t.clock, t.noises, t.blasts, t.flames, t.torpedoes, t.craters),
            (t.prints, t.tracks) )
      in
      same "all else" ~text:of_rest (rest t) (rest again);
      Alcotest.(check bool)
        "the ground" true
        (Option.is_none
           (Play.Ground.stands again.ground (place 150. 150.) ~step:10.))

(* Each thing one can be at, where there is a choice. *)
let test_choices () =
  let first =
    State.make Arena.open_field ~objectives:[] [ Arena.green_beret 50. 50. ]
  in
  let kept what change =
    let t = State.change first 0 change in
    match Keep.read (Keep.write t ~from:first) ~from:first with
    | None -> Alcotest.fail (what ^ " can't be read")
    | Some again ->
        same what ~text:text_of (State.find t 0) (State.find again 0)
  in
  List.iter
    (fun errand ->
      kept "an errand" (fun body ->
          { body with errand = Some (errand, 1, false) }))
    [ State.Stab; Lift; Board; Heal; Enter; Collect; Talk; Work ];
  List.iter
    (fun deed ->
      kept "a deed" (fun body -> { body with deed = Some (3, deed) }))
    [
      State.Stabs 1;
      Injects 2;
      Lays (3, place 4. 5.);
      Picks_up 6;
      Throws (place 7. 8.);
    ];
  List.iter
    (fun uniform -> kept "a uniform" (fun body -> { body with uniform }))
    [ State.Without; Folded; Wanted; Worn ];
  List.iter
    (fun under ->
      kept "a cover" (fun body ->
          { body with cover = Some { under; since = 1; hidden = false } }))
    [ `Snow; `Water ];
  List.iter
    (fun gait ->
      kept "a gait" (fun body -> { body with man = { body.man with gait } }))
    [ Play.Mission.Walking; Running; Crawling ];
  List.iter
    (fun ending ->
      kept "a round" (fun body ->
          {
            body with
            round =
              Some
                (Walk.along
                   [ Walk.stop (place 9. 9.); Walk.stop (place 20. 9.) ]
                   ending ~speed:1. ~from:(place 0. 0.) ~angle:0.);
          }))
    [ Walk.Round; Back; Stay; Again; Leave ]

let test_ground () =
  let shut = State.make Arena.open_field ~objectives:[] [] in
  let t =
    {
      shut with
      ground = Play.Ground.opened shut.ground (place 150. 150.) ~open_:false;
    }
  in
  let walls (t : State.t) =
    Option.is_none (Play.Ground.stands t.ground (place 150. 150.) ~step:10.)
  in
  Alcotest.(check (option bool))
    "what was shut stays so" (Some true)
    (Option.map walls (Keep.read (Keep.write t ~from:shut) ~from:shut))

let test_other () =
  let world people = Arena.world people in
  let one = world [ Arena.green_beret 50. 150. ] in
  let two = world [ Arena.green_beret 50. 150.; Arena.soldier 250. 150. ] in
  Alcotest.(check bool)
    "one of another mission is not taken" true
    (Option.is_none (World.read (World.write one ~from:one) ~from:two))

(* {1 Its file} *)

let test_file () =
  let folder = Filename.temp_dir "lovat" "" in
  let kept = { Kept.mission = 7; name = "the (second) tank"; rest = List [] } in
  Alcotest.(check (option string)) "none yet" None (Kept.name ~folder (Slot 2));
  Alcotest.(check (result unit string))
    "it is written" (Ok ())
    (Kept.save ~folder (Slot 2) kept);
  Alcotest.(check (option string))
    "its name" (Some "the (second) tank")
    (Kept.name ~folder (Slot 2));
  Alcotest.(check (option int))
    "its mission" (Some 7)
    (Option.map
       (fun (kept : Kept.t) -> kept.mission)
       (Result.to_option (Kept.load ~folder (Slot 2))));
  Alcotest.(check bool)
    "and not in another place" true
    (Result.is_error (Kept.load ~folder Quick));
  Array.iter
    (fun name -> Sys.remove (Filename.concat folder name))
    (Sys.readdir folder);
  Sys.rmdir folder

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "a kept game"
    [
      ( "what is written",
        [
          case "words" test_words;
          case "numbers" test_numbers;
          case "damaged" test_damaged;
          case "another version" test_versions;
        ] );
      ( "a mission",
        [
          case "goes on" test_mission;
          case "everything in it" test_everything;
          case "whatever one is at" test_choices;
          case "its ground" test_ground;
          case "another" test_other;
        ] );
      ("its file", [ case "written and read" test_file ]);
    ]
