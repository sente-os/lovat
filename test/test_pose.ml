module Animation = Formats.Animation
module World = Play.World
module Walk = Play.Walk

(* Each sequence with that many frames, of its length and its ticks. *)
let animation sequences =
  let text =
    String.concat "\n"
      (List.concat_map
         (fun (name, frames, length, ticks) ->
           Printf.sprintf "SEQUENCE \"%s\",%d,%d,%d" name frames length ticks
           :: List.concat
                (List.init frames (fun _ ->
                     [ "FRAME 1"; "SPRITE \"A.RLE\",0,0,0" ])))
         sequences)
  in
  match Animation.of_string text with
  | Ok animation -> animation
  | Error error -> Alcotest.fail (Animation.error_to_string error)

let man =
  animation
    [
      ("ANDAR", 8, 33, 0);
      ("REPOSO", 1, 0, 2);
      ("MUERTE1", 6, 0, 14);
      ("TUMBA", 1, 0, 1);
      ("ESCALAR_CICLICO", 8, 0, 14);
      ("LLEVABARRIL", 8, 33, 0);
      ("APUNTAPISTOLA", 1, 0, 2);
      ("APUNTAR", 1, 0, 2);
      ("EMBARCADO", 1, 40, 0);
      ("ARRASTRARSE", 8, 30, 0);
      ("CANONERO", 1, 0, 2);
      ("CANONERODISPARAR", 3, 0, 6);
    ]

let person =
  {
    World.number = 0;
    one =
      {
        Play.Mission.name = "";
        animation = "";
        role = Commando;
        gait = Walking;
        run = 6.;
        walk = Walk.standing { Formats.Place.x = 0.; y = 0.; z = 0. } ~angle:0.;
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
      };
    health = 1.;
    alive = true;
    move = None;
    tool = None;
    load = None;
    aims_at = None;
    aboard = false;
    covered = false;
    indoors = false;
    things = [];
    counts = [];
    gun = None;
    worked = 0;
  }

let shows what ?(animation = man) name frame person =
  let found = Play.Pose.of_person animation person in
  let same (sequence, at) =
    match Animation.find animation name with
    | Some expected -> expected == sequence && Int.equal at frame
    | None -> false
  in
  Alcotest.(check bool) what true (Option.fold found ~none:false ~some:same)

let moving name ~since ~again =
  Some { World.name; since; lasts = Float.infinity; again }

let test_still () =
  shows "he stands" "REPOSO" 0 person;
  shows "he aims" "APUNTAPISTOLA" 0 { person with tool = Some "IT_PISTOLA" };
  shows "a knife shows nowhere" "REPOSO" 0
    { person with tool = Some "IT_CUCHILLO" };
  shows "a soldier holds one" "APUNTAR" 0 { person with aims_at = Some 3 };
  shows "he sits" "EMBARCADO" 0 { person with aboard = true };
  shows "he holds a barrel" "LLEVABARRIL" 0
    { person with load = Some Barrel; tool = Some "IT_MANO" };
  shows "he lies, armed or not" "ARRASTRARSE" 0
    {
      person with
      one = { person.one with gait = Crawling };
      tool = Some "IT_PISTOLA";
    }

let test_moves () =
  let dies since =
    { person with alive = false; move = moving "MUERTE1" ~since ~again:false }
  in
  shows "he begins to fall" "MUERTE1" 0 (dies 0.);
  shows "he falls" "MUERTE1" 3 (dies 7.);
  shows "he lies there" "TUMBA" 0 (dies 14.);
  shows "a climb goes round" "ESCALAR_CICLICO" 12
    { person with move = moving "ESCALAR_CICLICO" ~since:21. ~again:true };
  shows "a move he has no pictures of" "REPOSO" 0
    { person with move = moving "BUCEAR" ~since:1. ~again:true }

let test_gunner () =
  let gunner =
    {
      person with
      one =
        {
          person.one with
          role =
            Soldier
              {
                temper = At_sight { settles = 20 };
                leaves = false;
                weapon = Nest;
                patrol = None;
              };
        };
      aims_at = Some 1;
    }
  in
  shows "he sits at the gun" "CANONERO" 0 gunner;
  shows "he fires it" "CANONERODISPARAR" 1
    { gunner with move = moving "DISPARAR" ~since:2. ~again:false };
  shows "he is dead" "TUMBA" 0
    {
      gunner with
      alive = false;
      move = moving "MUERTE1" ~since:20. ~again:false;
    }

let test_none () =
  shows "the only sequence there is" "X" 0 person
    ~animation:(animation [ ("X", 1, 0, 0) ]);
  Alcotest.(check bool)
    "none at all" true
    (Option.is_none (Play.Pose.of_person (animation []) person))

(* 5 pictures over 20 ticks, as a barrier rises. *)
let test_machine () =
  let animation = animation [ ("BARR", 5, 0, 20) ] in
  let after worked =
    let does =
      Play.Device.Barrier
        {
          control = None;
          part = None;
          twin = None;
          automatic = false;
          volume = None;
        }
    in
    {
      person with
      worked;
      one =
        {
          person.one with
          role = Device { does; explodes = None; slide = None };
        };
    }
  in
  shows "down" ~animation "BARR" 0 (after 0);
  shows "half up" ~animation "BARR" 2 (after 10);
  shows "up" ~animation "BARR" 4 (after 20)

let () =
  let case name test = Alcotest.test_case name `Quick test in
  Alcotest.run "pose"
    [
      ( "pose",
        [
          case "still" test_still;
          case "moving" test_moves;
          case "at a gun" test_gunner;
          case "with few pictures" test_none;
          case "a barrier" test_machine;
        ] );
    ]
