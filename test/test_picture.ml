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

(* A figure one pixel big, of colour 4, before a house that fills the map or
   behind it. *)
let test_scene () =
  let sprite = function
    | Some sprite -> sprite
    | None -> Alcotest.fail "no picture"
  in
  match
    ( Formats.Volumes.of_string (Made.map [ "RADIO 1"; tile "0,0,4,2,0,0" ]),
      Formats.Wad.of_string wad )
  with
  | Ok map, Ok wad -> (
      match Picture.Scene.make map wad with
      | Error (`No_picture name) -> Alcotest.fail name
      | Ok scene ->
          let shown at =
            let canvas = Canvas.create ~width:2 ~height:1 in
            Picture.Scene.draw scene canvas ~x:1 ~y:0 ~patches:[] ~rings:[]
              [
                {
                  at;
                  sprite = sprite (Formats.Wad.find wad "a.rle");
                  dx = 0;
                  dy = -snd (Formats.Place.on_map at);
                  mirrored = false;
                };
              ];
            let pixels = Canvas.pixels canvas in
            [ pixels.{0}; pixels.{1} ]
          in
          Alcotest.(check (list int))
            "before it" [ 2; 4 ]
            (shown { x = 1.; y = 5.; z = 0. });
          Alcotest.(check (list int))
            "behind it" [ 4; 2 ]
            (shown { x = 1.; y = 1.; z = 0. }))
  | Error _, _ | _, Error _ -> Alcotest.fail "the map was refused"

(* Two shapes side by side, over every pixel of a canvas 4 by 2, each once. *)
let test_tint () =
  let canvas = Picture.Canvas.create ~width:4 ~height:2 in
  let tint left right =
    Picture.Canvas.mix_within canvas
      [ (left, -1.); (right, -1.); (right, 5.); (left, 5.) ]
      0xffff
  in
  tint (-3.) 1.5;
  tint 1.5 9.;
  let once = Picture.Canvas.create ~width:4 ~height:2 in
  for y = 0 to 1 do
    for x = 0 to 3 do
      Picture.Canvas.mix once ~x ~y 0xffff
    done
  done;
  Alcotest.(check string)
    "every pixel once"
    (Picture.Canvas.to_ppm once)
    (Picture.Canvas.to_ppm canvas);
  Picture.Canvas.mix_within canvas [] 0;
  Picture.Canvas.mix_within canvas [ (1., 1.) ] 0;
  Alcotest.(check string)
    "nothing, for no shape"
    (Picture.Canvas.to_ppm once)
    (Picture.Canvas.to_ppm canvas)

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
      ("scene", [ case "before and behind" test_scene ]);
      ("canvas", [ case "tinted" test_tint ]);
    ]
