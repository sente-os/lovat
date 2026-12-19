(* 8 bits, one channel and 11025 samples a second, as the game's own are. *)
let wav length =
  let room = Buffer.create (44 + length) in
  let long n = Buffer.add_int32_le room (Int32.of_int n) in
  let short n = Buffer.add_int16_le room n in
  Buffer.add_string room "RIFF";
  long (36 + length);
  Buffer.add_string room "WAVEfmt ";
  long 16;
  short 1;
  short 1;
  long 11025;
  long 11025;
  short 1;
  short 8;
  Buffer.add_string room "data";
  long length;
  Buffer.add_string room (String.make length '\x90');
  Buffer.contents room

let get = function
  | Ok v -> v
  | Error error -> Alcotest.fail (Sound.error_to_string error)

let with_sound f () =
  let sound = get (Sound.open_ ()) in
  Fun.protect ~finally:(fun () -> Sound.close sound) (fun () -> f sound)

let count sound expected what =
  Alcotest.(check int) what expected (Sound.playing sound)

(* Waits for the driver, which plays in its own time. *)
let rec quiet sound tries =
  Sound.playing sound = 0
  || tries > 0
     && begin
       Thread.delay 0.02;
       quiet sound (tries - 1)
     end

let ends sound =
  let short = get (Sound.load sound (wav 1102)) in
  count sound 0 "nothing plays yet";
  Sound.play sound short ~left:0.5 ~right:1.;
  Sound.play sound short ~left:2. ~right:(-1.);
  count sound 2 "both play at once";
  Alcotest.(check bool) "they end" true (quiet sound 250)

let full sound =
  let long = get (Sound.load sound (wav 110250)) in
  for _ = 1 to 40 do
    Sound.play sound long ~left:0. ~right:0.
  done;
  count sound 32 "no more than 32"

let stopped sound =
  let long = get (Sound.load sound (wav 110250)) in
  let other = get (Sound.load sound (wav 110250)) in
  List.iter (fun one -> Sound.play sound one ~left:1. ~right:1.) [ long; other ];
  Alcotest.(check bool) "it plays" true (Sound.sounds sound long);
  Sound.stop sound long;
  Alcotest.(check (list bool))
    "it alone has stopped" [ false; true ]
    (List.map (Sound.sounds sound) [ long; other ])

let refused sound =
  let is_error bytes = Result.is_error (Sound.load sound bytes) in
  Alcotest.(check bool) "empty" true (is_error "");
  Alcotest.(check bool) "not a WAV" true (is_error "a picture, say")

let () =
  Unix.putenv "SDL_AUDIODRIVER" "dummy";
  let test name f = Alcotest.test_case name `Quick (with_sound f) in
  Alcotest.run "sound"
    [
      ( "sound",
        [
          test "plays several at once, each to its end" ends;
          test "leaves out what there is no room for" full;
          test "stops one" stopped;
          test "says what it can't read" refused;
        ] );
    ]
