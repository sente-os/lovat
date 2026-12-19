module Archive = Formats.Archive
module Sprite = Formats.Sprite
module Volumes = Formats.Volumes
module Wad = Formats.Wad

let test_archive () =
  match Archive.of_string (Made.archive "hello") with
  | Error error -> Alcotest.fail (Archive.error_to_string error)
  | Ok archive ->
      Alcotest.(check (list string))
        "its paths" [ "DATOS/NOTE.TXT" ] (Archive.paths archive);
      Alcotest.(check (option string))
        "whatever the case" (Some "hello")
        (Archive.find archive "Datos/Note.txt");
      Alcotest.(check (option string)) "absent" None (Archive.find archive "x")

(* Cut anywhere, a file is an error and never an exception. *)
let test_cut whole read () =
  for length = 0 to String.length whole - 1 do
    Alcotest.(check bool)
      (Printf.sprintf "cut at %d" length)
      false
      (read (String.sub whole 0 length))
  done

let test_folder_in_itself () =
  let looped = Made.entry ~name:"a" ~kind:1 ~size:0 ~start:0 ^ Made.last in
  Alcotest.(check bool) "ends" true (Result.is_ok (Archive.of_string looped))

let pixel =
  let print ppf = function
    | Sprite.Clear -> Format.fprintf ppf "clear"
    | Half colour -> Format.fprintf ppf "half %d" colour
    | Whole colour -> Format.fprintf ppf "whole %d" colour
  in
  let equal a b =
    match (a, b) with
    | Sprite.Clear, Sprite.Clear -> true
    | Half a, Half b | Whole a, Whole b -> Int.equal a b
    | (Clear | Half _ | Whole _), _ -> false
  in
  Alcotest.testable print equal

let runs =
  Made.runs ~name:"a.rle" ~data:"\xff\x01\x01\x07\xfe\x02\x08\x09" ~width:2
    ~height:2 ~palette:0

let picture wad name =
  match Wad.of_string wad with
  | Error error -> Alcotest.fail (Wad.error_to_string error)
  | Ok wad -> (
      match Wad.find wad name with
      | None -> Alcotest.fail "no such picture"
      | Some sprite -> sprite)

let test_runs () =
  let sprite = picture (Made.wad [ runs ]) "A.RLE" in
  let check what expected ~x ~y =
    Alcotest.check pixel what expected (Sprite.pixel sprite ~x ~y)
  in
  check "clear" Sprite.Clear ~x:0 ~y:0;
  check "whole" (Sprite.Whole 7) ~x:1 ~y:0;
  check "half" (Sprite.Half 8) ~x:0 ~y:1;
  check "half" (Sprite.Half 9) ~x:1 ~y:1

let test_rows () =
  let rows =
    Made.rows ~name:"b.bmp" ~data:"\001\002\001\002\003\004\003\004\001"
      ~width:2 ~height:2 ~palette:0
  in
  let sprite = picture (Made.wad [ runs; rows ]) "B.BMP" in
  Alcotest.check pixel "the second row" (Sprite.Whole 3)
    (Sprite.pixel sprite ~x:0 ~y:1)

let refused what picture () =
  match Wad.of_string (Made.wad [ picture ]) with
  | Error (Wad.Bad_picture name) -> Alcotest.(check string) what "A.RLE" name
  | Error (Wad.Damaged _ | Wad.Unknown_picture _) | Ok _ ->
      Alcotest.fail "taken, or refused for another reason"

let test_map () =
  let tile = "TILE 1,-2, 3, 4, 5, 6, 0,\"floor.RLE\",\"X L\"" in
  match Volumes.of_string (Made.map [ tile ]) with
  | Error error -> Alcotest.fail (Volumes.error_to_string error)
  | Ok
      {
        width;
        height;
        volumes = [ { name; y; bottom; height = high; tiles = [ tile ]; _ } ];
      } ->
      Alcotest.(check (pair int int)) "its size" (4, 2) (width, height);
      Alcotest.(check string) "the volume" "HOUSE" name;
      Alcotest.(check (list int))
        "where it stands" [ 2; 0; 10 ] [ y; bottom; high ];
      Alcotest.(check (list int))
        "the tile's numbers" [ 1; -2; 3; 4; 5; 6 ]
        [ tile.x; tile.y; tile.width; tile.height; tile.from_x; tile.from_y ];
      Alcotest.(check string) "its picture" "FLOOR.RLE" tile.picture;
      Alcotest.(check (list bool))
        "how it is shown" [ true; false; true ]
        [ tile.mirrored; tile.flipped; tile.light ]
  | Ok _ -> Alcotest.fail "not one volume of one tile"

let test_bad_map () =
  (match Volumes.of_string (Made.map [ "TILE 1,2" ]) with
  | Error (Volumes.Bad_line { line; text }) ->
      Alcotest.(check (pair int string)) "the line" (7, "TILE 1,2") (line, text)
  | Error Volumes.No_size | Ok _ -> Alcotest.fail "a short tile was taken");
  match Volumes.of_string "" with
  | Error Volumes.No_size -> ()
  | Error (Volumes.Bad_line _) | Ok _ -> Alcotest.fail "an empty map was taken"

let house lines at =
  match Volumes.of_string (Made.map lines) with
  | Ok { volumes = [ house ]; _ } -> Volumes.hides house at
  | Ok _ -> Alcotest.fail "not one volume"
  | Error error -> Alcotest.fail (Volumes.error_to_string error)

(* The house's middle is at 1, 2 and it is 10 high. *)
let test_hides () =
  let at x y z = { Formats.Place.x; y; z } in
  let round = house [ "RADIO 4" ] in
  Alcotest.(check bool) "behind a round one" true (round (at 1. 0. 0.));
  Alcotest.(check bool) "before it" false (round (at 1. 7. 0.));
  Alcotest.(check bool) "above it" false (round (at 1. 0. 10.));
  (* A wall that comes nearer from left to right. *)
  let wall =
    house [ "POINT -10,-10"; "POINT 10,10"; "POINT 10,11"; "POINT -10,-9" ]
  in
  Alcotest.(check bool) "before its far end" false (wall (at (-7.) (-3.) 0.));
  Alcotest.(check bool) "behind its near end" true (wall (at 9. 6. 0.));
  Alcotest.(check bool) "beside it" true (wall (at 30. 6. 0.))

let test_on_map () =
  Alcotest.(check (pair int int))
    "on the ground" (298, 229)
    (Formats.Place.on_map { x = 298.; y = 357.; z = 0. });
  Alcotest.(check (pair int int))
    "up in the air" (0, -77)
    (Formats.Place.on_map { x = 0.; y = 0.; z = 100. })

let found = function Some found -> found | None -> Alcotest.fail "not found"

let script text =
  match Formats.Script.of_string text with
  | Ok items -> items
  | Error error -> Alcotest.fail (Formats.Script.error_to_string error)

let test_script () =
  let items =
    script "# .A no\r\n.A [ .Place[ 1 -2.5 3 ]\r\n.B word ] .List [ ] .C 4\r\n"
  in
  let within = found (Formats.Script.list items "a") in
  Alcotest.(check (option string))
    "a word" (Some "word")
    (Formats.Script.word within "b");
  Alcotest.(check (option (float 0.)))
    "a number" (Some 4.)
    (Formats.Script.number items "c");
  Alcotest.(check bool)
    "a place" true
    (Formats.Script.place within "PLACE"
    = Some { Formats.Place.x = 1.; y = -2.5; z = 3. });
  Alcotest.(check bool)
    "only on its own level" true
    (Option.is_none (Formats.Script.field items "b"));
  Alcotest.(check bool)
    "a name without an item" true
    (Option.is_none (Formats.Script.field (script ".A .B 1") "a"));
  Alcotest.(check bool)
    "or anywhere" true
    (Option.is_some (Formats.Script.anywhere items "b"))

let test_bad_script () =
  (match Formats.Script.of_string "a\n]" with
  | Error (Unopened { line }) -> Alcotest.(check int) "the line" 2 line
  | Error Unclosed | Ok _ -> Alcotest.fail "a list without a start was taken");
  match Formats.Script.of_string "[ a" with
  | Error Unclosed -> ()
  | Error (Unopened _) | Ok _ -> Alcotest.fail "a list without an end was taken"

let animation =
  String.concat "\r\n"
    [
      "{";
      "NUM_SEQUENCES 2";
      "SEQUENCE \"WALK\",2,33,0";
      "FRAME 4";
      "SPRITE \"r.rle\",-1,-2,0";
      "SPRITE \"d.rle\",0,0,0";
      "SPRITE \"l.rle\",0,0,1";
      "SPRITE \"u.rle\",0,0,0";
      "FRAME 1";
      "SPRITE \"s.rle\",0,0,0";
      "CHAINSEQUENCE \"AIM\",0,0,4,\"WALK\",\"WALK\"";
      "}";
    ]

let test_animation () =
  match Formats.Animation.of_string animation with
  | Error error -> Alcotest.fail (Formats.Animation.error_to_string error)
  | Ok animation ->
      let walk = found (Formats.Animation.find animation "walk") in
      let shown ~frame angle =
        Option.map
          (fun (picture : Formats.Animation.picture) -> picture.name)
          (Formats.Animation.picture walk ~frame ~angle)
      in
      Alcotest.(check (float 0.))
        "how far" 33.
        (Formats.Animation.distance walk);
      Alcotest.(check (list (option string)))
        "each way"
        [ Some "r.rle"; Some "d.rle"; Some "l.rle"; Some "u.rle"; Some "r.rle" ]
        (List.map (shown ~frame:0) [ 0.; 90.; 180.; -90.; 350. ]);
      Alcotest.(check (option string))
        "round and round" (Some "s.rle") (shown ~frame:3 90.);
      let aim = found (Formats.Animation.find animation "AIM") in
      Alcotest.(check bool)
        "a sequence without pictures" true
        (Option.is_none (Formats.Animation.picture aim ~frame:0 ~angle:0.))

let test_bad_animation () =
  match Formats.Animation.of_string "SPRITE \"a\",0,0,0" with
  | Error (Bad_line { line; _ }) -> Alcotest.(check int) "the line" 1 line
  | Ok _ -> Alcotest.fail "a picture outside a sequence was taken"

(* Red above green, and beside each the other. *)
let bitmap what bytes () =
  match Formats.Bitmap.of_string bytes with
  | Error error -> Alcotest.fail (Formats.Bitmap.error_to_string error)
  | Ok sprite ->
      let red = 0xf800 and green = 0x07e0 in
      List.iter
        (fun (x, y, colour) ->
          Alcotest.check pixel
            (Printf.sprintf "%s, at %d, %d" what x y)
            (Sprite.Whole colour)
            (Sprite.pixel sprite ~x ~y))
        [ (0, 0, red); (1, 0, green); (0, 1, green); (1, 1, red) ]

let plain_bitmap =
  Made.bitmap ~packing:0 ~width:2 ~height:2 "\001\000xx\000\001xx"

let packed_bitmap =
  Made.bitmap ~packing:1 ~width:2 ~height:2
    "\001\001\001\000\000\000\001\000\001\001\000\001"

(* Three written out, one skipped, and a run of two. *)
let test_written_out () =
  let bytes =
    Made.bitmap ~packing:1 ~width:6 ~height:1
      "\000\003\001\000\001x\000\002\001\000\002\001\000\001"
  in
  match Formats.Bitmap.of_string bytes with
  | Error error -> Alcotest.fail (Formats.Bitmap.error_to_string error)
  | Ok sprite ->
      let red = Sprite.Whole 0xf800 and green = Sprite.Whole 0x07e0 in
      Alcotest.(check (list pixel))
        "each"
        [ green; red; green; red; green; green ]
        (List.init 6 (fun x -> Sprite.pixel sprite ~x ~y:0))

let run_bitmap =
  Made.bitmap ~packing:4 ~width:2 ~height:2 "\002\000\001\002\001\000"

let bad_bitmap what bytes () =
  match Formats.Bitmap.of_string bytes with
  | Error (Damaged _ | Bad_pixels | Unknown_kind) -> ()
  | Ok _ -> Alcotest.fail (what ^ " was taken")

let test_font () =
  match Formats.Font.of_string Made.font with
  | Error error -> Alcotest.fail (Formats.Font.error_to_string error)
  | Ok font -> (
      let letter = Formats.Font.letter font in
      Alcotest.(check bool)
        "a letter it has not" true
        (Option.is_none (letter 'B'));
      (match letter ' ' with
      | None -> Alcotest.fail "no space"
      | Some space ->
          Alcotest.(check int) "a space's advance" 7 space.advance;
          Alcotest.(check (option int)) "draws nothing" None (space.solid 0 0));
      match letter 'A' with
      | None -> Alcotest.fail "no A"
      | Some a ->
          Alcotest.(check (list int))
            "its numbers" [ 2; 1; 1; 3; 3 ]
            [ a.width; a.height; a.left; a.down; a.advance ];
          Alcotest.(check (list (option int)))
            "its ink" [ Some 7; None; None ]
            [ a.solid 0 0; a.solid 1 0; a.solid 2 0 ])

let test_texts () =
  let texts =
    Formats.Texts.of_string
      "PLAC Somewhere \r\n0000 - A line# a remark\n\n0001\nno\nPLAC Else\n"
  in
  Alcotest.(check (list (option string)))
    "each"
    [ Some "Somewhere"; Some "- A line"; Some ""; None ]
    (List.map (Formats.Texts.find texts) [ "PLAC"; "0000"; "0001"; "0002" ])

let test_tips () =
  let tips = Formats.Tips.of_string "1 2  3 4 KEY0\r\nnone\n5 6 7 x KEY1\n" in
  Alcotest.(check (list (pair string (list int))))
    "the one that is"
    [ ("KEY0", [ 1; 2; 3; 4 ]) ]
    (List.map
       (fun ({ x; y; width; height; key } : Formats.Tips.tip) ->
         (key, [ x; y; width; height ]))
       tips)

let test_recoloured () =
  match Wad.of_string (Made.wad [ runs ]) with
  | Error error -> Alcotest.fail (Wad.error_to_string error)
  | Ok wad -> (
      Alcotest.(check bool)
        "a palette it has not" true
        (Option.is_none (Wad.find_as wad "a.rle" ~palette:"none"));
      match Wad.find_as wad "a.rle" ~palette:"pressed.pal" with
      | None -> Alcotest.fail "not found"
      | Some sprite ->
          Alcotest.check pixel "its colours" (Sprite.Whole 7)
            (Sprite.pixel sprite ~x:1 ~y:0))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "formats"
    [
      ( "archive",
        [
          case "finds a file" test_archive;
          case "cut short"
            (test_cut (Made.archive "hello") (fun s ->
                 Result.is_ok (Archive.of_string s)));
          case "a folder within itself" test_folder_in_itself;
        ] );
      ( "pictures",
        [
          case "runs" test_runs;
          case "rows" test_rows;
          case "in another palette" test_recoloured;
          case "cut short"
            (test_cut (Made.wad [ runs ]) (fun s ->
                 Result.is_ok (Wad.of_string s)));
          case "too few pixels"
            (refused "refused"
               (Made.runs ~name:"a.rle" ~data:"\xff\x01" ~width:2 ~height:2
                  ~palette:0));
          case "too many pixels"
            (refused "refused"
               (Made.runs ~name:"a.rle" ~data:"\xff\x09" ~width:2 ~height:2
                  ~palette:0));
          case "no such palette"
            (refused "refused"
               (Made.runs ~name:"a.rle" ~data:"\xff\x04" ~width:2 ~height:2
                  ~palette:1));
        ] );
      ( "bitmaps",
        [
          case "plain" (bitmap "plain" plain_bitmap);
          case "in Windows' runs" (bitmap "packed" packed_bitmap);
          case "written out" test_written_out;
          case "in the original's runs" (bitmap "runs" run_bitmap);
          case "cut short"
            (test_cut plain_bitmap (fun s ->
                 Result.is_ok (Formats.Bitmap.of_string s)));
          case "cut short, in Windows' runs"
            (test_cut packed_bitmap (fun s ->
                 Result.is_ok (Formats.Bitmap.of_string s)));
          case "too wide a run"
            (bad_bitmap "a run past the row"
               (Made.bitmap ~packing:1 ~width:2 ~height:1 "\003\001\000\001"));
          case "too many rows"
            (bad_bitmap "a row past the last"
               (Made.bitmap ~packing:1 ~width:2 ~height:1
                  "\000\000\001\001\000\001"));
          case "of another kind"
            (bad_bitmap "packing 3"
               (Made.bitmap ~packing:3 ~width:2 ~height:1 "xxxx"));
        ] );
      ( "words",
        [
          case "letters" test_font;
          case "damaged letters" (fun () ->
              match
                Formats.Font.of_string
                  (Made.u16 16 ^ String.make 24 '\255' ^ "x")
              with
              | Error (Bad_letter _) -> ()
              | Error (Damaged _) | Ok _ -> Alcotest.fail "taken");
          case "texts" test_texts;
          case "parts of a map" test_tips;
        ] );
      ( "map",
        [
          case "a tile" test_map;
          case "damaged" test_bad_map;
          case "what a volume hides" test_hides;
          case "places" test_on_map;
        ] );
      ("scripts", [ case "fields" test_script; case "damaged" test_bad_script ]);
      ( "animations",
        [ case "a sequence" test_animation; case "damaged" test_bad_animation ]
      );
    ]
