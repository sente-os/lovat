module Canvas = Picture.Canvas

let wad =
  Made.wad
    [
      Made.runs ~name:"-a.rle" ~data:"\002\002\006" ~width:2 ~height:1
        ~palette:0;
      Made.runs ~name:"a.rle" ~data:"\002\002\004" ~width:2 ~height:1 ~palette:0;
      Made.runs ~name:"h.rle" ~data:"\xfe\002\002\004" ~width:2 ~height:1
        ~palette:0;
    ]

(* Of one colour throughout, each pixel shown. *)
let block ~width ~height colour =
  match
    Formats.Sprite.make ~width ~height ~palette:(Array.make 256 colour)
      ~colours:(Bytes.make (width * height) '\000')
      ~cover:(Bytes.make (width * height) '\002')
  with
  | Ok sprite -> sprite
  | Error `Sizes_differ -> Alcotest.fail "a block's own sizes"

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

(* Its own house's volume changes, as when that is blown up, and is drawn as
   if it had been so from the start. *)
let test_ruin () =
  let tiles = [ tile "0,0,2,1,0,0"; tile ~picture:"-a.rle" "2,0,2,1,0,0" ] in
  match
    (Formats.Volumes.of_string (Made.map tiles), Formats.Wad.of_string wad)
  with
  | Ok map, Ok wad -> (
      let shown scene =
        let pixels = Canvas.pixels (Picture.Scene.map scene) in
        List.init (Bigarray.Array1.dim pixels) (fun n -> pixels.{n})
      in
      match Picture.Scene.make map wad with
      | Error (`No_picture name) -> Alcotest.fail name
      | Ok scene -> (
          let swap =
            { Formats.Volumes.volume = "house"; pictures = [ ("A.RLE", None) ] }
          in
          match Picture.Scene.change scene [ swap ] with
          | Error (`No_picture name) -> Alcotest.fail name
          | Ok ruin ->
              Alcotest.(check (list int))
                "the ruin alone" [ 0; 0; 2; 6; 0; 0; 0; 0 ] (shown ruin);
              Alcotest.(check (list int))
                "the house as it was" [ 2; 4; 0; 0; 0; 0; 0; 0 ] (shown scene)))
  | Error _, _ | _, Error _ -> Alcotest.fail "the map was refused"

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
                  beneath = false;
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

(* Two figures in one place, the nearer one first in the list, then beneath. *)
let test_beneath () =
  match
    (Formats.Volumes.of_string (Made.map []), Formats.Wad.of_string wad)
  with
  | Ok map, Ok pictures -> (
      match Picture.Scene.make map pictures with
      | Error (`No_picture name) -> Alcotest.fail name
      | Ok scene ->
          let shown ~beneath =
            let canvas = Canvas.create ~width:1 ~height:1 in
            let figure y colour beneath =
              let at = { Formats.Place.x = 0.; y; z = 0. } in
              {
                Picture.Scene.at;
                sprite = block ~width:1 ~height:1 colour;
                dx = 0;
                dy = -snd (Formats.Place.on_map at);
                mirrored = false;
                beneath;
              }
            in
            Picture.Scene.draw scene canvas ~x:0 ~y:0 ~patches:[] ~rings:[]
              [ figure 2. 7 beneath; figure 1. 9 false ];
            (Canvas.pixels canvas).{0}
          in
          Alcotest.(check int) "the nearer is over" 7 (shown ~beneath:false);
          Alcotest.(check int) "the boat is under" 9 (shown ~beneath:true))
  | Error _, _ | _, Error _ -> Alcotest.fail "the map was refused"

(* An I, five wide and seven high, in the middle of eleven by eleven. *)
let test_words () =
  let canvas = Canvas.create ~width:11 ~height:11 in
  Picture.Words.draw canvas ~x:5 ~y:2 ~size:1 0xffff "I";
  let pixels = Canvas.pixels canvas in
  let row y =
    String.init 11 (fun x -> if pixels.{(y * 11) + x} = 0 then '.' else '#')
  in
  Alcotest.(check (list string))
    "an I"
    ([ "....###...." ]
    @ List.init 5 (fun _ -> ".....#.....")
    @ [ "....###...."; "..........." ])
    (List.init 8 (fun y -> row (y + 2)))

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

module Panel = Picture.Panel

let panel ?(health = 1.) ?(height = 300) buttons =
  let face =
    { Panel.portrait = block ~width:38 ~height:38 2; health; led = false }
  in
  Panel.make
    ~frame:(block ~width:62 ~height:44 1)
    ~blood:(block ~width:9 ~height:40 3)
    ~width:400 ~height [ face; face ]
    (List.map
       (fun (width, height) ->
         {
           Panel.button = block ~width ~height 4;
           outline = None;
           chosen = false;
         })
       buttons)

let part =
  Alcotest.testable
    (fun ppf -> function
      | Panel.Face n -> Format.fprintf ppf "face %d" n
      | Panel.Item n -> Format.fprintf ppf "item %d" n)
    (fun a b ->
      match (a, b) with
      | Panel.Face a, Panel.Face b | Panel.Item a, Panel.Item b -> Int.equal a b
      | (Panel.Face _ | Panel.Item _), _ -> false)

let test_clicks () =
  let on what expected panel (x, y) =
    Alcotest.(check (option part)) what expected (Panel.at panel ~x ~y)
  in
  let wide = panel [ (50, 100); (20, 100) ] in
  on "a face" (Some (Panel.Face 0)) wide (10, 10);
  on "the second" (Some (Panel.Face 1)) wide (80, 10);
  on "the map" None wide (200, 200);
  on "an item" (Some (Panel.Item 0)) wide (390, 50);
  on "one under it, in the middle" (Some (Panel.Item 1)) wide (369, 150);
  on "beside that" None wide (390, 150);
  let low = panel ~height:150 [ (50, 100); (20, 100) ] in
  on "no room under it" (Some (Panel.Item 1)) low (330, 50);
  on "taller than the picture" (Some (Panel.Item 0))
    (panel ~height:50 [ (50, 100) ])
    (390, 10)

let test_health () =
  let blood health =
    let canvas = Canvas.create ~width:400 ~height:300 in
    Panel.draw (panel ~health []) canvas;
    let pixels = Canvas.pixels canvas in
    List.length
      (List.filter
         (fun y -> Int.equal pixels.{(y * 400) + 55} 3)
         (List.init 300 Fun.id))
  in
  Alcotest.(check (list int))
    "how high it stands" [ 40; 20; 1; 0; 40 ]
    (List.map blood [ 1.; 0.5; 0.001; 0.; 7. ])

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
          case "a ruin" test_ruin;
          case "a picture missing" test_missing;
        ] );
      ( "scene",
        [ case "before and behind" test_scene; case "beneath" test_beneath ] );
      ("words", [ case "a letter" test_words ]);
      ("canvas", [ case "tinted" test_tint ]);
      ( "panel",
        [
          case "what a click is on" test_clicks;
          case "a man's health" test_health;
        ] );
    ]
