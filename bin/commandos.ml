module Canvas = Picture.Canvas

let ( let* ) = Result.bind
let view_width = 800
let view_height = 600

(* How near an edge the mouse scrolls from, and how far in a second. *)
let edge = 12
let scroll_speed = 700.
let within ~low ~high n = Float.max low (Float.min high n)

let typed game key =
  match key with
  | 'c' -> Game.lie_down game
  | 's' -> Game.stand_up game
  | 'x' -> Game.take game [ "IT_CUCHILLO" ]
  | 'g' -> Game.take game [ "IT_PISTOLA" ]
  | 'm' -> Game.take game [ "IT_METRALLETA" ]
  | 'j' -> Game.take game [ "IT_ARPON" ]
  | 'h' -> Game.take game [ "IT_MANO" ]
  | 'k' -> Game.take game [ "IT_BOTIQUIN" ]
  | 'f' -> Game.take game [ "IT_CAMUFLARSE" ]
  | 'd' -> Game.take game [ "IT_TRAJEBUZO" ]
  | 'q' -> Game.take game [ "IT_SEGNUELO" ]
  | 'i' -> Game.take game [ "IT_ACTSENUELOON"; "IT_ACTSENUELOOFF" ]
  | '\n' when Option.is_some (Game.outcome game) -> Game.again game
  | '0' .. '9' -> Game.lead game (Char.code key - Char.code '0')
  | _ -> game

(* RGB565, all of its red. *)
let mark_colour = 0xf800

let draw_mark canvas ~left ~top ~right ~bottom =
  for x = left to right do
    Canvas.set canvas ~x ~y:top mark_colour;
    Canvas.set canvas ~x ~y:bottom mark_colour
  done;
  for y = top to bottom do
    Canvas.set canvas ~x:left ~y mark_colour;
    Canvas.set canvas ~x:right ~y mark_colour
  done

(* Between two corners, whichever they are. *)
let mark (x0, y0) (x1, y1) f =
  f ~left:(Int.min x0 x1) ~top:(Int.min y0 y1) ~right:(Int.max x0 x1)
    ~bottom:(Int.max y0 y1)

(* RGB565, all of every colour. *)
let white = 0xffff

let draw_outcome canvas outcome =
  let words =
    match (outcome : Play.World.outcome) with
    | Won -> "MISSION ACCOMPLISHED"
    | Lost -> "MISSION FAILED"
  in
  let middle = Canvas.width canvas / 2 and y = Canvas.height canvas / 3 in
  Picture.Words.draw canvas ~x:middle ~y ~size:5 white words;
  Picture.Words.draw canvas ~x:middle ~y:(y + 60) ~size:2 white
    "ENTER BEGINS IT AGAIN"

let draw_pointer game canvas ~left ~top (x, y) =
  Option.iter
    (fun (sprite, across, down) ->
      for row = 0 to Formats.Sprite.height sprite - 1 do
        for column = 0 to Formats.Sprite.width sprite - 1 do
          Canvas.lay canvas
            ~x:(x - across + column)
            ~y:(y - down + row)
            (Formats.Sprite.pixel sprite ~x:column ~y:row)
        done
      done)
    (Game.pointer game ~x:(left + x) ~y:(top + y))

(* A press of the right button that goes no further than this is a click. *)
let still = 4

(* Moves the view until the window is closed, or for [frames] frames, over the
   map and back, and says how fast they were. *)
let view game speaker ~frames =
  let width = Int.min view_width (Game.width game) in
  let height = Int.min view_height (Game.height game) in
  let sdl result = Result.map_error Window.error_to_string result in
  let* window = sdl (Window.open_ ~title:"Commandos" ~width ~height) in
  let furthest_x = float_of_int (Game.width game - width) in
  let furthest_y = float_of_int (Game.height game - height) in
  let canvas = Canvas.create ~width ~height in
  let began = Window.seconds () in
  let rec frame game ~x ~y ~marked ~count ~last ~slowest =
    let now = Window.seconds () in
    let passed = now -. last in
    let slowest = if count < 10 then 0. else Float.max slowest passed in
    let input = Window.input window in
    let finished =
      match frames with Some frames -> count >= frames | None -> false
    in
    if input.quit || finished then (
      if count > 0 && Option.is_some frames then
        Printf.printf "%d frames, %.1f a second, the slowest %.1f ms\n" count
          (float_of_int count /. (now -. began))
          (slowest *. 1000.);
      Ok ())
    else
      let by back forward =
        let step = scroll_speed *. passed in
        (if forward then step else 0.) -. if back then step else 0.
      in
      let at side = match input.mouse with Some m -> side m | None -> false in
      let x, y =
        match frames with
        | Some _ ->
            let along = 0.5 -. (0.5 *. cos (float_of_int count /. 90.)) in
            (furthest_x *. along, furthest_y *. along)
        | None ->
            ( x
              +. by
                   (input.left || at (fun (mx, _) -> mx < edge))
                   (input.right || at (fun (mx, _) -> mx >= width - edge)),
              y
              +. by
                   (input.up || at (fun (_, my) -> my < edge))
                   (input.down || at (fun (_, my) -> my >= height - edge)) )
      in
      let x = within ~low:0. ~high:furthest_x x in
      let y = within ~low:0. ~high:furthest_y y in
      (* A window that was hidden or held for long is no time in the game. *)
      let game = Game.after (Float.min passed 0.1) game in
      let left = int_of_float x and top = int_of_float y in
      let game = String.fold_left typed game input.typed in
      let game =
        match input.click with
        | Some { at = click_x, click_y; double; shift } -> (
            let x = left + click_x and y = top + click_y in
            let panel = Game.panel game ~width ~height in
            match Picture.Panel.at panel ~x:click_x ~y:click_y with
            | Some part -> Game.click_panel game part
            | None ->
                if shift then Game.show_view game ~x ~y
                else Game.click game ~x ~y ~double)
        | None -> game
      in
      (* From where the right button went down to where the mouse is, on the
         map, as the view may move meanwhile. *)
      let here =
        Option.map (fun (mx, my) -> (left + mx, top + my)) input.mouse
      in
      let game, marked =
        match (marked, here) with
        | Some (from, _), Some here when input.marking ->
            (game, Some (from, here))
        | None, Some here when input.marking -> (game, Some (here, here))
        | Some _, None when input.marking -> (game, marked)
        | Some (((x0, y0) as from), ((x1, y1) as until)), _ ->
            if Int.abs (x1 - x0) <= still && Int.abs (y1 - y0) <= still then
              (Game.put_away game, None)
            else (mark from until (Game.lead_within game), None)
        | None, _ -> (game, None)
      in
      Speaker.play speaker (Game.cues game)
        ~x:(left + (width / 2))
        ~y:(top + (height / 2))
        ~width;
      Game.draw game canvas ~x:left ~y:top;
      Picture.Panel.draw (Game.panel game ~width ~height) canvas;
      Option.iter
        (fun ((x0, y0), (x1, y1)) ->
          mark (x0 - left, y0 - top) (x1 - left, y1 - top) (draw_mark canvas))
        marked;
      Option.iter (draw_outcome canvas) (Game.outcome game);
      Option.iter (draw_pointer game canvas ~left ~top) input.mouse;
      let* () =
        sdl
          (Window.show window (Canvas.pixels canvas) ~picture_width:width ~x:0
             ~y:0)
      in
      frame game ~x ~y ~marked ~count:(count + 1) ~last:now ~slowest
  in
  Fun.protect
    ~finally:(fun () -> Window.close window)
    (fun () ->
      let start_x, start_y = Game.start game in
      let x =
        within ~low:0. ~high:furthest_x (float_of_int (start_x - (width / 2)))
      in
      let y =
        within ~low:0. ~high:furthest_y (float_of_int (start_y - (height / 2)))
      in
      frame game ~x ~y ~marked:None ~count:0 ~last:began ~slowest:0.)

let save game path =
  let canvas =
    Canvas.create ~width:(Game.width game) ~height:(Game.height game)
  in
  Game.draw game canvas ~x:0 ~y:0;
  Picture.Panel.draw
    (Game.panel game ~width:(Game.width game) ~height:(Game.height game))
    canvas;
  match
    Out_channel.with_open_bin path (fun channel ->
        Out_channel.output_string channel (Canvas.to_ppm canvas))
  with
  | () -> Ok ()
  | exception Sys_error message -> Error message

let usage =
  "commandos <the game's folder> [--mission N] [--after SECONDS] [--view N] \
   [--lead N] [--picture FILE.ppm | --frames N]"

let () =
  let folder = ref None in
  let mission = ref 0 in
  let seconds = ref 0. in
  let picture = ref None in
  let frames = ref None in
  let view_of = ref None in
  let lead = ref 0 in
  Arg.parse
    [
      ("--mission", Arg.Set_int mission, "N the mission's number, from 0");
      ( "--after",
        Arg.Set_float seconds,
        "SECONDS begin that long into the mission" );
      ( "--picture",
        Arg.String (fun path -> picture := Some path),
        "FILE save the whole map as a PPM file, and open no window" );
      ( "--view",
        Arg.Int (fun n -> view_of := Some n),
        "N show what guard N sees, counted from 1" );
      ("--lead", Arg.Set_int lead, "N begin with commando N chosen, from 1");
      ( "--frames",
        Arg.Int (fun n -> frames := Some n),
        "N scroll by itself for N frames, and say how fast they were" );
    ]
    (fun path -> folder := Some path)
    usage;
  let outcome =
    match !folder with
    | None -> Error usage
    | Some folder -> (
        let* game, archive = Game.load ~folder ~mission:!mission in
        let game = Game.after !seconds game in
        let game = Game.lead game !lead in
        let game = Option.fold !view_of ~none:game ~some:(Game.view_of game) in
        match !picture with
        | Some path -> save game path
        | None ->
            let speaker = Speaker.open_ archive in
            Fun.protect
              ~finally:(fun () -> Speaker.close speaker)
              (fun () -> view game speaker ~frames:!frames))
  in
  match outcome with
  | Ok () -> ()
  | Error message ->
      prerr_endline ("commandos: " ^ message);
      exit 1
