module Canvas = Picture.Canvas

let ( let* ) = Result.bind
let first_size = (1024, 768)
let smallest = (640, 480)

(* A small map's window is no smaller than the smallest. *)
let sizes game =
  let most (a, b) (c, d) = (Int.max a c, Int.max b d) in
  let least (a, b) (c, d) = (Int.min a c, Int.min b d) in
  let largest = most smallest (Screen.largest game) in
  (largest, least first_size largest)

(* Plays until the window is closed, or for [frames] frames, over the map and
   back, and says how fast they were. *)
let play game speaker ~zoom ~frames =
  let sdl result = Result.map_error Window.error_to_string result in
  let largest, size = sizes game in
  let* window = sdl (Window.open_ ~title:"Commandos" ~smallest ~largest size) in
  let began = Window.seconds () in
  let rec frame screen ~count ~last ~slowest =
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
      (* A window that was hidden or held for long is no time in the game. *)
      let screen = Screen.after (Float.min passed 0.1) input screen in
      let screen =
        if Option.is_none frames then screen
        else
          Screen.look_along screen
            (0.5 -. (0.5 *. cos (float_of_int count /. 90.)))
      in
      let canvas = Screen.draw screen in
      let x, y = Screen.middle screen in
      Speaker.say speaker (Screen.said screen);
      Speaker.play speaker (Screen.cues screen) ~x ~y
        ~width:(Screen.across screen);
      let* () =
        sdl
          (Window.show window (Canvas.pixels canvas)
             ~width:(Canvas.width canvas) ~height:(Canvas.height canvas))
      in
      frame screen ~count:(count + 1) ~last:now ~slowest
  in
  Fun.protect
    ~finally:(fun () -> Window.close window)
    (fun () ->
      let briefed = Option.is_some frames in
      let screen = Screen.zoomed (Screen.make game ~briefed size) zoom in
      frame screen ~count:0 ~last:began ~slowest:0.)

let save game path =
  let canvas =
    Canvas.create ~width:(Game.width game) ~height:(Game.height game)
  in
  Game.draw game canvas ~x:0 ~y:0;
  match
    Out_channel.with_open_bin path (fun channel ->
        Out_channel.output_string channel (Canvas.to_ppm canvas))
  with
  | () -> Ok ()
  | exception Sys_error message -> Error message

let usage =
  "commandos <the game's folder> [--mission N] [--after SECONDS] [--view N] \
   [--lead N] [--zoom SCALE] [--picture FILE.ppm | --frames N]"

let () =
  let folder = ref None in
  let mission = ref 0 in
  let seconds = ref 0. in
  let picture = ref None in
  let frames = ref None in
  let view_of = ref None in
  let lead = ref 0 in
  let zoom = ref 1. in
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
      ("--lead", Arg.Set_int lead, "N begin with the commando of key N chosen");
      ("--zoom", Arg.Set_float zoom, "SCALE begin with the map that large");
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
              (fun () -> play game speaker ~zoom:!zoom ~frames:!frames))
  in
  match outcome with
  | Ok () -> ()
  | Error message ->
      prerr_endline ("commandos: " ^ message);
      exit 1
