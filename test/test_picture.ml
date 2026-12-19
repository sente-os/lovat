module Canvas = Picture.Canvas

let wad =
  Made.wad
    [
      Made.runs ~name:"-a.rle" ~data:"\002\002\006" ~width:2 ~height:1
        ~palette:0;
      Made.runs ~name:"-b.rle" ~data:"\002\002\005" ~width:2 ~height:1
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

(* 3 wide and 2 high, each pixel a colour of its own, and what is cut of it. *)
let test_part () =
  let colours = Bytes.of_string "\000\001\002\003\004\005" in
  let whole =
    match
      Formats.Sprite.make ~width:3 ~height:2 ~palette:(Array.init 256 Fun.id)
        ~colours ~cover:(Bytes.make 6 '\002')
    with
    | Ok sprite -> sprite
    | Error `Sizes_differ -> Alcotest.fail "its own sizes"
  in
  let cut ~x ~y ~width ~height =
    Option.map
      (fun part ->
        List.init (Formats.Sprite.height part) (fun y ->
            List.init (Formats.Sprite.width part) (fun x ->
                match Formats.Sprite.pixel part ~x ~y with
                | Clear -> -1
                | Half colour | Whole colour -> colour)))
      (Formats.Sprite.part whole ~x ~y ~width ~height)
  in
  let rows = Alcotest.(check (option (list (list int)))) in
  rows "its right side"
    (Some [ [ 1; 2 ]; [ 4; 5 ] ])
    (cut ~x:1 ~y:0 ~width:2 ~height:2);
  rows "no more than there is" (Some [ [ 5 ] ])
    (cut ~x:2 ~y:1 ~width:90 ~height:90);
  rows "nothing beside it" None (cut ~x:3 ~y:0 ~width:2 ~height:2)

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
      | Ok scene ->
          let swap =
            {
              Formats.Volumes.volume = "house";
              pictures = [ ("A.RLE", None) ];
              only = None;
            }
          in
          let ruin = Picture.Scene.change scene [ swap ] in
          Alcotest.(check (list int))
            "the ruin alone" [ 0; 0; 2; 6; 0; 0; 0; 0 ] (shown ruin);
          Alcotest.(check (list int))
            "the house as it was" [ 2; 4; 0; 0; 0; 0; 0; 0 ] (shown scene))
  | Error _, _ | _, Error _ -> Alcotest.fail "the map was refused"

(* Two hidden pictures of one name, side by side: what the archive calls -B, a
   script asks for as B, and it is to show in one of the two places alone. And
   another place, for which a script asks for what no archive has. *)
let test_one_place () =
  let tiles =
    [
      tile ~picture:"-b.rle" "0,0,2,1,0,0";
      tile ~picture:"-b.rle" "2,0,2,1,0,0";
      tile "0,1,2,1,0,0";
    ]
  in
  match
    (Formats.Volumes.of_string (Made.map tiles), Formats.Wad.of_string wad)
  with
  | Ok map, Ok wad -> (
      match Picture.Scene.make map wad with
      | Error (`No_picture name) -> Alcotest.fail name
      | Ok scene ->
          let shows what expected ~pictures ~only =
            let swap = { Formats.Volumes.volume = "HOUSE"; pictures; only } in
            let pixels =
              Canvas.pixels
                (Picture.Scene.map (Picture.Scene.change scene [ swap ]))
            in
            Alcotest.(check (list int))
              what expected
              (List.init (Bigarray.Array1.dim pixels) (fun n -> pixels.{n}))
          in
          shows "at its own place" [ 0; 0; 2; 5; 2; 4; 0; 0 ]
            ~pictures:[ ("-B.RLE", Some "B.RLE") ]
            ~only:(Some { x = 2; y = 0; mirrored = false });
          shows "all but what is missing" [ 2; 5; 2; 5; 0; 0; 0; 0 ]
            ~pictures:[ ("A.RLE", Some "NONE.RLE"); ("-B.RLE", Some "B.RLE") ]
            ~only:None)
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
            Picture.Scene.draw scene canvas ~x:1 ~y:0 ~patches:[] ~prints:[]
              ~rings:[]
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
            Picture.Scene.draw scene canvas ~x:0 ~y:0 ~patches:[] ~prints:[]
              ~rings:[]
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

(* A canvas 2 by 2 pasted over the edges of one 3 by 2. *)
let test_paste () =
  let from = Canvas.create ~width:2 ~height:2 in
  List.iter
    (fun (x, y, n) -> Canvas.set from ~x ~y n)
    [ (0, 0, 1); (1, 0, 2); (0, 1, 3); (1, 1, 4) ];
  let shown x y =
    let canvas = Canvas.create ~width:3 ~height:2 in
    Canvas.paste canvas ~from ~x ~y;
    let pixels = Canvas.pixels canvas in
    List.init 6 (fun n -> pixels.{n})
  in
  Alcotest.(check (list int)) "within" [ 0; 1; 2; 0; 3; 4 ] (shown 1 0);
  Alcotest.(check (list int))
    "left and up" [ 4; 0; 0; 0; 0; 0 ] (shown (-1) (-1));
  Alcotest.(check (list int)) "right and down" [ 0; 0; 0; 0; 0; 1 ] (shown 2 1);
  Alcotest.(check (list int)) "away" [ 0; 0; 0; 0; 0; 0 ] (shown 3 (-2))

let test_letters () =
  match Formats.Font.of_string Made.font with
  | Error error -> Alcotest.fail (Formats.Font.error_to_string error)
  | Ok font ->
      Alcotest.(check int) "how wide" 13 (Picture.Letters.width font "A? A");
      let canvas = Canvas.create ~width:16 ~height:5 in
      let grey n = { Formats.Colour.red = n; green = n; blue = n } in
      Picture.Letters.draw canvas font ~x:1 ~y:1 ~ink:(grey 0) ~paper:(grey 255)
        "A? A";
      let pixels = Canvas.pixels canvas in
      let ink = Formats.Colour.on_screen (grey 136) in
      Alcotest.(check (list (pair int int)))
        "where the ink is"
        [ ((4 * 16) + 2, ink); ((4 * 16) + 12, ink) ]
        (List.filter
           (fun (_, colour) -> colour <> 0)
           (List.init (16 * 5) (fun n -> (n, pixels.{n}))))

module Notebook = Picture.Notebook

let test_notebook () =
  let shows what expected notebook =
    Alcotest.(check (float 0.001)) what expected (Notebook.shown notebook)
  in
  let away = Notebook.away ~width:10 ~height:20 in
  shows "its edge" 0.2 away;
  shows "less of a wide one" 0.13 (Notebook.away ~width:20 ~height:10);
  let over = Notebook.after 1. ~over:true in
  shows "nothing, unpulled" 0.2 (over (over away));
  let pulled = Notebook.pull away in
  shows "slowly" 0.25 (over pulled);
  shows "then faster" 0.35 (over (over pulled));
  let out = Notebook.after 10. ~over:true (over pulled) in
  shows "whole" 1. out;
  shows "and stays" 1. (over out);
  Alcotest.(check bool) "is out" true (Notebook.is_out out);
  let gone = Notebook.after 1. ~over:false out in
  Alcotest.(check bool) "let go" false (Notebook.is_out gone);
  shows "slides back" 0.95 gone;
  shows "with the mouse over it again" 0.85 (over gone);
  shows "to its edge" 0.2 (Notebook.after 20. ~over:false (over gone))

module Panel = Picture.Panel

(* As the original's is: clear, six wide, along its inner edge. *)
let strap ~height colour =
  let width = 36 in
  let cover =
    Bytes.init (width * height) (fun n ->
        if n mod width < 6 then '\000' else '\002')
  in
  match
    Formats.Sprite.make ~width ~height ~palette:(Array.make 256 colour)
      ~colours:(Bytes.make (width * height) '\000')
      ~cover
  with
  | Ok sprite -> sprite
  | Error `Sizes_differ -> Alcotest.fail "a strap's own sizes"

let button ?(outline = 9) width height colour =
  {
    Panel.face = block ~width ~height colour;
    outline = Some (block ~width ~height outline);
  }

let pictures =
  {
    Panel.bar = (block ~width:100 ~height:45 10, block ~width:90 ~height:45 11);
    strap = (strap ~height:50 12, strap ~height:40 13);
    frame = block ~width:62 ~height:44 1;
    blood = block ~width:9 ~height:36 3;
    lie_down = button 40 20 20;
    stand_up = button 20 40 21;
    help = button 18 34 22;
    camera = button 55 69 23;
    eye = button 52 45 24;
    knapsack = block ~width:112 ~height:149 14;
    corner = button 23 22 25;
  }

let panel ?(side = Panel.Right) ?(health = 1.) ?shown ?(dots = []) ?items men =
  let notebook =
    Option.map
      (fun shown ->
        {
          Panel.page = block ~width:100 ~height:200 15;
          shown;
          dots;
          drawn = [];
          seen = None;
        })
      shown
  in
  Panel.make pictures ~width:640 ~height:480 ~side ?notebook ?items
    (List.init men (fun _ ->
         {
           Panel.portrait = block ~width:38 ~height:38 2;
           health;
           flashes = false;
         }))

let part =
  let name = function
    | Panel.Face n -> Printf.sprintf "face %d" n
    | Item n -> Printf.sprintf "item %d" n
    | Lie_down -> "lie down"
    | Stand_up -> "stand up"
    | Help -> "help"
    | Camera -> "camera"
    | Eye -> "eye"
    | Corner -> "corner"
    | Page (x, y) -> Printf.sprintf "page %d, %d" x y
    | Bare -> "bare"
  in
  Alcotest.testable
    (fun ppf part -> Format.pp_print_string ppf (name part))
    (fun a b -> String.equal (name a) (name b))

let on what expected panel (x, y) =
  Alcotest.(check (option part)) what expected (Panel.at panel ~x ~y)

let test_bar () =
  let two = panel 2 in
  on "a face" (Some (Panel.Face 0)) two (10, 10);
  on "the second" (Some (Panel.Face 1)) two (75, 10);
  on "between them" (Some Panel.Bare) two (68, 10);
  on "lie down, right of them" (Some Panel.Lie_down) two (145, 20);
  on "stand up" (Some Panel.Stand_up) two (200, 20);
  on "help" (Some Panel.Help) two (495, 20);
  on "the camera, below the bar" (Some Panel.Camera) two (530, 60);
  on "the eye" (Some Panel.Eye) two (639, 0);
  on "the map" None two (300, 200);
  on "no more than one face" (Some Panel.Lie_down) (panel 1) (120, 20)

let test_sides () =
  let right = panel 0 and left = panel ~side:Panel.Left 0 in
  on "the strap" (Some Panel.Bare) right (610, 300);
  on "the map beside it" None right (603, 300);
  on "moved to the left" (Some Panel.Bare) left (29, 300);
  on "which leaves the right" None left (610, 300);
  let room side =
    let left, top, width, height = Panel.room ~width:640 ~height:480 ~side in
    [ left; top; width; height ]
  in
  Alcotest.(check (list int))
    "what is left" [ 0; 45; 610; 435 ] (room Panel.Right);
  Alcotest.(check (list int))
    "and on the other side" [ 30; 45; 610; 435 ] (room Panel.Left)

let test_knapsack () =
  let items =
    [
      { Panel.button = button 30 30 4; x = 10; y = 20 };
      { Panel.button = button 30 30 5; x = 30; y = -40 };
      { Panel.button = button 10 10 6; x = 12; y = 22 };
    ]
  in
  let right = panel ~items 0 and left = panel ~side:Panel.Left ~items 0 in
  on "itself" (Some Panel.Bare) right (630, 470);
  on "a thing" (Some (Panel.Item 0)) right (565, 378);
  on "one above it, over the map" (Some (Panel.Item 1)) right (570, 300);
  on "a later one is over it" (Some (Panel.Item 2)) right (543, 357);
  on "as in a mirror" (Some (Panel.Item 0)) left (75, 375);
  on "nothing on the map beside it" None left (130, 470);
  on "not there without things" None (panel 0) (550, 470)

let test_pages () =
  let away = panel ~shown:0.2 0 and out = panel ~shown:1. 0 in
  on "its edge, over the strap" (Some (Panel.Page (5, 13))) away (625, 60);
  on "the map beside it" None away (600, 60);
  on "once it is out" (Some (Panel.Page (60, 13))) out (600, 60);
  on "its corner" (Some Panel.Corner) out (550, 230);
  on "under it" (Some Panel.Bare) out (625, 250);
  on "from the left"
    (Some (Panel.Page (85, 13)))
    (panel ~side:Panel.Left ~shown:0.2 0)
    (5, 60)

let colour_at ?over panel ~x ~y =
  let canvas = Canvas.create ~width:640 ~height:480 in
  Panel.draw panel ?over canvas;
  (Canvas.pixels canvas).{(y * 640) + x}

let test_drawn () =
  let shows what expected ?over panel (x, y) =
    Alcotest.(check int) what expected (colour_at ?over panel ~x ~y)
  in
  let items = [ { Panel.button = button 30 30 4; x = 10; y = 20 } ] in
  let whole = panel ~shown:1. ~items 1 in
  shows "the bar" 10 whole (70, 5);
  shows "its second picture" 11 whole (101, 5);
  shows "and again" 11 whole (400, 5);
  shows "the strap" 12 (panel 0) (620, 50);
  shows "and on to the bottom" 13 (panel 0) (620, 479);
  shows "the notebook over it" 15 whole (620, 50);
  shows "a thing" 4 whole (540, 355);
  shows "with the mouse over it" 9 ~over:(Panel.Item 0) whole (540, 355);
  shows "over another" 4 ~over:(Panel.Item 1) whole (540, 355);
  let dotted = panel ~shown:1. ~dots:[ (50, 60, 30); (-50, 60, 31) ] 0 in
  shows "a dot" 30 dotted (590, 107);
  shows "and none beside the page" 0 dotted (490, 107);
  shows "the corner" 25 whole (550, 230);
  shows "with the mouse over that" 9 ~over:Panel.Corner whole (550, 230)

(* What is left for the map and what the panel draws leave nothing of the frame
   before to be seen. *)
let test_whole side () =
  let canvas = Canvas.create ~width:640 ~height:480 in
  let left, top, width, height = Panel.room ~width:640 ~height:480 ~side in
  for y = top to top + height - 1 do
    for x = left to left + width - 1 do
      Canvas.set canvas ~x ~y 1
    done
  done;
  Panel.draw (panel ~side 0) canvas;
  let pixels = Canvas.pixels canvas in
  let bare =
    List.filter (fun n -> Int.equal pixels.{n} 0) (List.init (640 * 480) Fun.id)
  in
  Alcotest.(check int) "pixels not drawn" 0 (List.length bare)

let test_health () =
  let blood health =
    let canvas = Canvas.create ~width:640 ~height:480 in
    Panel.draw (panel ~health 1) canvas;
    let pixels = Canvas.pixels canvas in
    let rows =
      List.filter
        (fun y -> Int.equal pixels.{(y * 640) + 55} 3)
        (List.init 45 Fun.id)
    in
    (List.length rows, List.fold_left (fun _ y -> Some y) None rows)
  in
  Alcotest.(check (list (pair int (option int))))
    "how high it stands, and where it ends"
    [ (36, Some 38); (18, Some 38); (1, Some 38); (0, None); (36, Some 38) ]
    (List.map blood [ 1.; 0.5; 0.001; 0.; 7. ])

(* {1 The view} *)

module View = Picture.View

let view () = View.make ~map:(2000, 1000) ~room:(600, 400)
let place = Alcotest.(pair int int)
let part = Alcotest.(pair (pair int int) (pair int int))

let seen t =
  let left, top, width, height = View.seen t in
  ((left, top), (width, height))

let test_look () =
  let t = View.look_at (view ()) (1000, 500) in
  Alcotest.check part "round the middle" ((700, 300), (600, 400)) (seen t);
  Alcotest.check place "the middle" (1000, 500) (View.middle t);
  Alcotest.check place "from the screen" (710, 320) (View.on_map t (10, 20));
  Alcotest.check place "and back" (10, 20) (View.on_screen t (710, 320));
  Alcotest.check part "not over an edge"
    ((1400, 0), (600, 400))
    (seen (View.look_at t (1990, 3)));
  Alcotest.check part "moved"
    ((710, 280), (600, 400))
    (seen (View.move t ~across:10. ~down:(-20.)));
  Alcotest.check part "at the end"
    ((1400, 600), (600, 400))
    (seen (View.along t 1.))

let test_zoom () =
  let t = View.look_at (view ()) (1000, 500) in
  let twice = View.scaled t 2. in
  Alcotest.check place "the middle stays" (1000, 500) (View.middle twice);
  Alcotest.check part "half as much" ((850, 400), (301, 201)) (seen twice);
  Alcotest.check place "from the screen" (855, 410) (View.on_map twice (10, 20));
  Alcotest.check place "and back" (10, 20) (View.on_screen twice (855, 410));
  Alcotest.check part "back at its own size" (seen t)
    (seen (View.scaled twice 1.));
  let scale n = View.scale (View.scaled t n) in
  Alcotest.(check (float 1e-6)) "no larger than" 3.4 (scale 9.);
  Alcotest.(check (float 1e-6)) "no smaller than its room" 0.4 (scale 0.01);
  let all = View.scaled t 0. in
  Alcotest.check place "the room is full" (600, 400) (View.shown all);
  let larger = View.in_room all (1000, 900) in
  Alcotest.(check (float 1e-6)) "and stays so" 0.9 (View.scale larger)

let test_small_map () =
  let t = View.make ~map:(300, 200) ~room:(600, 400) in
  Alcotest.check place "its own size" (300, 200) (View.shown t);
  Alcotest.check part "all of it"
    ((0, 0), (300, 200))
    (seen (View.look_at t (10, 190)));
  Alcotest.(check (float 1e-6)) "no smaller" 1. (View.scale (View.scaled t 0.2));
  Alcotest.check place "larger" (600, 400) (View.shown (View.scaled t 2.))

(* Whatever the scale and the place, what is seen is within the map, and the
   pixel drawn is the one that a click there would be on. *)
let test_view_drawn () =
  let map_width = 50 and map_height = 40 in
  let colour x y = (y * map_width) + x + 1 in
  List.iter
    (fun (scale, at) ->
      let t = View.make ~map:(map_width, map_height) ~room:(20, 15) in
      let t = View.look_at (View.scaled t scale) at in
      let left, top, width, height = View.seen t in
      Alcotest.(check bool)
        "within the map" true
        (left >= 0 && top >= 0
        && left + width <= map_width
        && top + height <= map_height);
      let part = Canvas.create ~width ~height in
      for y = 0 to height - 1 do
        for x = 0 to width - 1 do
          Canvas.set part ~x ~y (colour (left + x) (top + y))
        done
      done;
      let screen = Canvas.create ~width:22 ~height:18 in
      View.draw t part ~onto:screen ~x:2 ~y:3;
      for y = 0 to 14 do
        for x = 0 to 19 do
          let on_x, on_y = View.on_map t (x, y) in
          Alcotest.(check int)
            "the pixel clicked on" (colour on_x on_y)
            (Canvas.pixels screen).{((y + 3) * 22) + x + 2}
        done
      done)
    [
      (1., (25, 20));
      (0., (25, 20));
      (0.7, (3, 39));
      (0.55, (49, 39));
      (1.3, (49, 0));
      (2.9, (17, 23));
      (3.4, (49, 39));
    ]

module Panes = Picture.Panes

let test_panes () =
  let rooms t = Panes.rooms t ~left:10 ~top:40 ~width:701 ~height:503 in
  let apart (x, y, w, h) (x', y', w', h') =
    x + w <= x' || x' + w' <= x || y + h <= y' || y' + h' <= y
  in
  let rec all_apart = function
    | [] -> true
    | room :: rest -> List.for_all (apart room) rest && all_apart rest
  in
  let inside (x, y, w, h) =
    x >= 10 && y >= 40 && w > 0 && h > 0 && x + w <= 711 && y + h <= 543
  in
  List.iter
    (fun key ->
      (* Once round all the ways there are, and on. *)
      let t = ref Panes.one in
      for _ = 1 to 5 do
        t := Panes.pressed key !t;
        Alcotest.(check int) "so many" (key - 1) (Panes.count !t);
        Alcotest.(check bool) "apart" true (all_apart (rooms !t));
        Alcotest.(check bool) "inside" true (List.for_all inside (rooms !t))
      done)
    [ 2; 3; 4; 5; 6; 7 ];
  let two = Panes.pressed 3 Panes.one in
  Alcotest.(check bool)
    "the same key again is another way" true
    (rooms two <> rooms (Panes.pressed 3 two))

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
          case "part of a picture" test_part;
          case "a ruin" test_ruin;
          case "a ruin at one place" test_one_place;
          case "a picture missing" test_missing;
        ] );
      ( "scene",
        [ case "before and behind" test_scene; case "beneath" test_beneath ] );
      ("words", [ case "a letter" test_words ]);
      ("letters", [ case "words" test_letters ]);
      ("canvas", [ case "tinted" test_tint; case "pasted" test_paste ]);
      ("notebook", [ case "slides" test_notebook ]);
      ( "view",
        [
          case "where it looks" test_look;
          case "nearer and further" test_zoom;
          case "a small map" test_small_map;
          case "drawn" test_view_drawn;
        ] );
      ( "panel",
        [
          case "the bar" test_bar;
          case "at either side" test_sides;
          case "the knapsack" test_knapsack;
          case "the notebook" test_pages;
          case "drawn in order" test_drawn;
          case "no gap beside the strap" (test_whole Panel.Right);
          case "nor at the left" (test_whole Panel.Left);
          case "a man's health" test_health;
        ] );
      ("panes", [ case "divided" test_panes ]);
    ]
