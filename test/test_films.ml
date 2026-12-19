module Briefing = Formats.Briefing
module Cinepak = Formats.Cinepak

let case name test = Alcotest.test_case name `Quick test

(* {1 Briefings} *)

let script =
  {|*** A FILM ***
0 STARTVIDEO #TOY.AVI
600 STARTWAVE #TOY.WAV %Words, and more.
0 VIDEO #1
0 STARTGOTO #B hut $12
0 STARTGOTO #[3 4] L
0 STARTZOOM #0.5 R $7
0 WAITZOOM
1 NOTHING KNOWN
0000
0 BREAK|}

let test_briefing () =
  let step wait act stay = { Briefing.wait; act; stay } in
  let expected =
    [
      step 0 (Film "TOY.AVI") 0;
      step 600 (Tell { wave = "TOY.WAV"; words = Some "Words, and more." }) 0;
      step 0 (Map_shown true) 0;
      step 0 (Go_to (Of "HUT", { most = 50.; gains = 3.5 })) 12;
      step 0 (Go_to (At (3, 4), { most = 25.; gains = 1.75 })) 0;
      step 0 (Scale_to (0.5, { most = 0.06; gains = 0.03 })) 7;
      step 0 Scale_over 0;
      step 0 Break 0;
    ]
  in
  Alcotest.(check bool)
    "its steps" true
    (List.equal
       (fun (a : Briefing.step) b -> Stdlib.( = ) a b)
       expected
       (Briefing.of_string script))

(* {1 Films} *)

let big n = String.init 2 (fun k -> Char.chr ((n lsr (8 * (1 - k))) land 255))
let chunk kind body = big kind ^ big (String.length body + 4) ^ body

(* A picture of four by four in one strip. *)
let picture chunks =
  let body = String.concat "" chunks in
  let strip =
    big 0x1000
    ^ big (String.length body + 12)
    ^ big 0 ^ big 0 ^ big 4 ^ big 4 ^ body
  in
  let length = String.length strip + 10 in
  "\001\000" ^ big length ^ big 4 ^ big 4 ^ big 1 ^ strip

(* Two entries of four greys: the first's are white, the last's black. *)
let book = chunk 0x2200 "\255\255\255\255\000\000\000\000\000\000\000\000"

let test_film () =
  let film = Cinepak.make ~width:4 ~height:4 in
  let at x y = Bigarray.Array1.get (Cinepak.pixels film) ((y * 4) + x) in
  let next bytes = Result.is_ok (Cinepak.next film bytes) in
  Alcotest.(check bool)
    "a picture" true
    (next (picture [ book; chunk 0x3200 "\000" ]));
  Alcotest.(check int) "white" 0xffff (at 3 3);
  Alcotest.(check bool)
    "the next" true
    (next (picture [ book; chunk 0x3200 "\001" ]));
  Alcotest.(check int) "black" 0 (at 0 0);
  Alcotest.(check bool)
    "cut off" false
    (next (String.sub (picture [ book; chunk 0x3200 "\000" ]) 0 9));
  Alcotest.(check int) "as it was" 0 (at 0 0)

let little n = String.init 4 (fun k -> Char.chr ((n lsr (8 * k)) land 255))
let part name body = name ^ little (String.length body) ^ body

let avi ~packed =
  let head =
    little 80_000 ^ String.make 28 '\000' ^ little 4 ^ little 2
    ^ String.make 16 '\000'
  in
  let form = String.make 16 '\000' ^ packed ^ String.make 20 '\000' in
  part "RIFF"
    ("AVI "
    ^ part "LIST"
        ("hdrl" ^ part "avih" head
        ^ part "LIST" ("strl" ^ part "strh" "vids" ^ part "strf" form)
        ^ part "LIST" ("strl" ^ part "strh" "auds" ^ part "strf" "form"))
    ^ part "LIST"
        ("movi"
        ^ part "LIST" ("rec " ^ part "00dc" "onee" ^ part "01wb" "sound1")
        ^ part "00dc" "twoo" ^ part "01wb" "sound2"))

let test_avi () =
  match Formats.Avi.of_string (avi ~packed:"cvid") with
  | Error error -> Alcotest.fail (Formats.Avi.error_to_string error)
  | Ok { width; height; each; pictures; sound } ->
      Alcotest.(check (pair int int)) "its size" (4, 2) (width, height);
      Alcotest.(check (float 1e-9)) "a picture's time" 0.08 each;
      Alcotest.(check (array string))
        "its pictures" [| "onee"; "twoo" |] pictures;
      Alcotest.(check (option string))
        "its sound"
        (Some
           (part "RIFF"
              ("WAVE" ^ part "fmt " "form" ^ part "data" "sound1sound2")))
        sound

let test_bad_avi () =
  let says message bytes =
    Alcotest.(check string)
      "what is wrong" message
      (match Formats.Avi.of_string bytes with
      | Ok _ -> "nothing"
      | Error error -> Formats.Avi.error_to_string error)
  in
  says "it is not a film" "RIFF";
  says "it is a film packed as \"mp43\", which is not known"
    (avi ~packed:"mp43")

(* {1 The names} *)

let test_pcx () =
  let header =
    "\x0a\x05\x01\x08" ^ "\000\000\000\000" ^ "\002\000\001\000"
    ^ String.make 53 '\000' ^ "\001" ^ "\004\000" ^ String.make 60 '\000'
  in
  let palette =
    "\000\255\000" ^ "\255\255\255" ^ String.make (254 * 3) '\000'
  in
  (* Four bytes a row, of which three are seen. *)
  let pixels = "\xc3\001" ^ "\000" ^ "\000\xc2\001\000" in
  match Formats.Pcx.of_string (header ^ pixels ^ palette) with
  | Error error -> Alcotest.fail (Formats.Pcx.error_to_string error)
  | Ok sprite ->
      let is x y expected =
        Alcotest.(check bool)
          (Printf.sprintf "at %d, %d" x y)
          true
          (match (Formats.Sprite.pixel sprite ~x ~y, expected) with
          | Whole colour, `White -> colour = 0xffff
          | Clear, `Clear -> true
          | (Whole _ | Half _ | Clear), (`White | `Clear) -> false)
      in
      is 0 0 `White;
      is 2 0 `White;
      is 0 1 `Clear;
      is 1 1 `White

let () =
  Alcotest.run "films"
    [
      ("briefings", [ case "their steps" test_briefing ]);
      ( "films",
        [
          case "pictures" test_film;
          case "what they are in" test_avi;
          case "damaged" test_bad_avi;
        ] );
      ("names", [ case "their pictures" test_pcx ]);
    ]
