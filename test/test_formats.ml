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
        volumes = [ { name; y; bottom; height = high; tiles = [ tile ] } ];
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
      ("map", [ case "a tile" test_map; case "damaged" test_bad_map ]);
    ]
