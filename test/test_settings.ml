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

let pair = Alcotest.(option (pair int int))

let test_passwords () =
  let makes = Play.Password.make and reads = Play.Password.read in
  List.iteri
    (fun n mission ->
      if n > 0 then
        List.iter
          (fun merit ->
            Alcotest.check pair
              (Printf.sprintf "mission %d, merit %d" mission merit)
              (Some (mission, merit))
              (Option.bind (makes ~mission ~merit) reads))
          [ 0; n; 3 * n ])
    Play.Campaign.missions;
  Alcotest.(check (list (option string)))
    "none for the first, nor for a lesson" [ None; None ]
    [ makes ~mission:0 ~merit:0; makes ~mission:21 ~merit:0 ];
  match makes ~mission:20 ~merit:57 with
  | None -> Alcotest.fail "none for the last"
  | Some word ->
      Alcotest.check pair "in small letters"
        (Some (20, 57))
        (reads (String.lowercase_ascii word));
      let wrong =
        List.init 5 (fun n ->
            String.mapi
              (fun at c ->
                if at <> n then c else if Char.equal c 'P' then 'J' else 'P')
              word)
      in
      (* One letter of 32 checks the rest, so now and then one gets by; but
         none does for this word. *)
      List.iter
        (fun word ->
          Alcotest.(check bool) word false (reads word = Some (20, 57)))
        (wrong @ [ ""; "P"; word ^ "P"; "?????" ])

let test_arrived () =
  let t = Settings.arrived Settings.usual ~mission:3 ~merit:4 in
  Alcotest.(check int) "all of the merit" 4 (Settings.merit t);
  Alcotest.(check (list int))
    "and the missions before it" [ 0; 1; 2; 3 ] (Settings.reached t);
  let better = Settings.arrived t ~mission:3 ~merit:99 in
  Alcotest.(check int) "no more than there is" 9 (Settings.merit better);
  Alcotest.(check int)
    "and never less" 9
    (Settings.merit (Settings.arrived better ~mission:3 ~merit:0))

let test_rank () =
  let before_last merit = Settings.arrived Settings.usual ~mission:20 ~merit in
  let is_given t = List.exists (Int.equal 20) (Settings.reached t) in
  Alcotest.(check (list int))
    "one for every six" [ 0; 4; 5; 9 ]
    (List.map (fun n -> Settings.rank (before_last n)) [ 5; 29; 30; 57 ]);
  Alcotest.(check (list bool))
    "the last mission asks for five" [ false; true ]
    [ is_given (before_last 29); is_given (before_last 30) ]

let test_users () =
  let home = Filename.temp_dir "commandos" "users" in
  let module Users = Play.Users in
  let last () = Users.name (Users.last ~home) in
  Alcotest.(check string) "nobody yet" "" (last ());
  Alcotest.(check (list bool))
    "what is no name" [ true; true; true ]
    (List.map
       (fun name -> Option.is_none (Users.named name))
       [ " "; "../up"; "a/b" ]);
  match Users.named " ann-2 " with
  | None -> Alcotest.fail "it is a name"
  | Some ann ->
      let folder = Users.folder ~home ann in
      Alcotest.(check bool) "is new" false (Users.is_known ~home ann);
      let mine = { Settings.usual with volume = 3 } in
      Alcotest.(check bool)
        "chosen, and kept" true
        (Users.choose ~home ann = Ok () && Settings.save ~folder mine = Ok ());
      Alcotest.(check string) "played last" "ANN-2" (last ());
      Alcotest.(check bool) "is known" true (Users.is_known ~home ann);
      Alcotest.(check (list int))
        "each has settings of their own" [ 3; Settings.loudest ]
        (List.map
           (fun user ->
             (Settings.load ~folder:(Users.folder ~home user)).volume)
           [ ann; Users.usual ])

let () =
  Alcotest.run "settings"
    [
      ( "settings",
        [ case "kept" test_kept; case "how far one has come" test_reached ] );
      ( "passwords",
        [
          case "there and back" test_passwords;
          case "what they bring" test_arrived;
        ] );
      ("ranks", [ case "by merit" test_rank ]);
      ("users", [ case "each their own" test_users ]);
    ]
