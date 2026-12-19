module Canvas = Picture.Canvas

let wad =
  Made.wad
    [
      Made.runs ~name:"a.rle" ~data:"\002\002\004" ~width:2 ~height:1 ~palette:0;
      Made.runs ~name:"h.rle" ~data:"\xfe\002\002\004" ~width:2 ~height:1
        ~palette:0;
    ]

let draw tiles =
  match
    (Formats.Volumes.of_string (Made.map tiles), Formats.Wad.of_string wad)
  with
  | Ok map, Ok wad -> Picture.Map.draw map wad
  | Error error, _ -> Alcotest.fail (Formats.Volumes.error_to_string error)
  | _, Error error -> Alcotest.fail (Formats.Wad.error_to_string error)

let shows what expected tiles () =
  match draw tiles with
  | Error (`No_picture name) -> Alcotest.fail name
  | Ok canvas ->
      let pixels = Canvas.pixels canvas in
      Alcotest.(check (list int))
        what expected
        (List.init (Bigarray.Array1.dim pixels) (fun i -> pixels.{i}))

let tile ?(picture = "a.rle") ?(how = "   ") numbers =
  Printf.sprintf "TILE %s,0,\"%s\",\"%s\"" numbers picture how

let test_missing () =
  match draw [ tile ~picture:"none.rle" "0,0,2,1,0,0" ] with
  | Error (`No_picture name) ->
      Alcotest.(check string) "its name" "NONE.RLE" name
  | Ok _ -> Alcotest.fail "drawn without its picture"

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "picture"
    [
      ( "map",
        [
          case "a tile where it is"
            (shows "drawn" [ 0; 2; 4; 0; 0; 0; 0; 0 ] [ tile "1,0,2,1,0,0" ]);
          case "repeated"
            (shows "drawn" [ 4; 2; 4; 2; 4; 2; 4; 2 ] [ tile "0,0,4,2,1,0" ]);
          case "mirrored"
            (shows "drawn" [ 4; 2; 0; 0; 0; 0; 0; 0 ]
               [ tile ~how:"X  " "0,0,2,1,0,0" ]);
          case "part of one mirrored"
            (shows "drawn" [ 4; 0; 0; 0; 2; 0; 0; 0 ]
               [ tile ~how:"X  " "0,0,1,1,0,0"; tile ~how:"X  " "0,1,1,1,1,0" ]);
          case "over the edge"
            (shows "drawn" [ 4; 0; 0; 0; 0; 0; 0; 0 ] [ tile "-1,0,2,1,0,0" ]);
          case "half over another"
            (shows "drawn" [ 2; 4; 0; 0; 0; 0; 0; 0 ]
               [ tile "0,0,2,1,0,0"; tile ~picture:"h.rle" "0,0,2,1,0,0" ]);
          case "hidden"
            (shows "drawn" [ 0; 0; 0; 0; 0; 0; 0; 0 ]
               [ tile ~picture:"-a.rle" "0,0,2,1,0,0" ]);
          case "a picture missing" test_missing;
        ] );
    ]
