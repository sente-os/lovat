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
  let folder = Filename.temp_dir "commandos" "" in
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
          case "its ground" test_ground;
          case "another" test_other;
        ] );
      ("its file", [ case "written and read" test_file ]);
    ]
