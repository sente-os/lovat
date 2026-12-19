module Settings = Play.Settings

let case name test = Alcotest.test_case name `Quick test

let test_kept () =
  let mine =
    Settings.won
      { Settings.usual with volume = 3; speaks = false }
      ~mission:0 ~merit:40
  in
  let read = Settings.of_string (Settings.to_string mine) in
  Alcotest.(check bool) "as it was" true (read = mine);
  Alcotest.(check bool)
    "what can't be read" true
    (Settings.of_string "volume 99\nspeaks maybe\nnonsense\nwon x y"
    = Settings.usual)

let test_reached () =
  let reached settings = Settings.reached settings in
  let won mission merit settings = Settings.won settings ~mission ~merit in
  Alcotest.(check (list int)) "the first" [ 0 ] (reached Settings.usual);
  let settings = won 0 40 Settings.usual in
  Alcotest.(check (list int)) "and the next" [ 0; 1 ] (reached settings);
  let all = List.fold_left (fun t n -> won n 1 t) settings [ 1; 2; 3 ] in
  Alcotest.(check (list int)) "in their order" [ 0; 1; 2; 3; 6 ] (reached all);
  let again = won 21 500 (won 0 10 settings) in
  Alcotest.(check int) "the best, and no training" 40 (Settings.merit again);
  Alcotest.(check int) "twenty of them" 20 (List.length Play.Campaign.missions)

let () =
  Alcotest.run "settings"
    [
      ( "settings",
        [ case "kept" test_kept; case "how far one has come" test_reached ] );
    ]
