module Canvas = Picture.Canvas

let ( let* ) = Result.bind
let first_size = (1024, 768)
let smallest = (640, 480)

(* As large as any screen: no map is larger. *)
let largest = (7680, 4320)

(* Plays until the player leaves, or for [frames] frames, and says how fast they
   were. *)
let play files ~folder ~full ~mission ~frames =
  let sdl result = Result.map_error Window.error_to_string result in
  let* window =
    sdl
      (Window.open_ ~title:"Commandos: Behind Enemy Lines" ~full ~smallest
         ~largest first_size)
  in
  let began = Window.seconds () in
  let rec frame front ~count ~last ~slowest =
    let now = Window.seconds () in
    let passed = now -. last in
    let slowest = if count < 10 then 0. else Float.max slowest passed in
    let input = Window.input window in
    let finished =
      match frames with Some frames -> count >= frames | None -> false
    in
    if input.quit || Front.left front || finished then (
      if count > 0 && Option.is_some frames then
        Printf.printf "%d frames, %.1f a second, the slowest %.1f ms\n" count
          (float_of_int count /. (now -. began))
          (slowest *. 1000.);
      Ok ())
    else
      (* A window that was hidden or held for long is no time in the game. *)
      let front = Front.after (Float.min passed 0.1) input front in
      let canvas = Front.draw front in
      let* () =
        sdl
          (Window.show window (Canvas.pixels canvas)
             ~width:(Canvas.width canvas) ~height:(Canvas.height canvas))
      in
      frame front ~count:(count + 1) ~last:now ~slowest
  in
  Fun.protect
    ~finally:(fun () -> Window.close window)
    (fun () ->
      let* front = Front.make files ~folder ~size:first_size ~quick:mission in
      Fun.protect
        ~finally:(fun () -> Front.close front)
        (fun () -> frame front ~count:0 ~last:began ~slowest:0.))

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
  "lovat <the game's folder> [--windowed | --fullscreen] [--mission N [--after \
   SECONDS] [--view N] [--picture FILE.ppm]] [--settings FOLDER] [--frames N]"

let () =
  (* A line to another computer that broke is found where it is used. *)
  Sys.set_signal Sys.sigpipe Signal_ignore;
  let folder = ref None in
  let mission = ref None in
  let seconds = ref 0. in
  let picture = ref None in
  let frames = ref None in
  let view_of = ref None in
  let full = ref false in
  let settings =
    ref
      (Play.Settings.folder
         ~home:(Option.value (Sys.getenv_opt "HOME") ~default:"."))
  in
  Arg.parse
    [
      ("--windowed", Arg.Clear full, " play in a window, as it does unasked");
      ("--fullscreen", Arg.Set full, " play on the whole screen");
      ( "--mission",
        Arg.Int (fun n -> mission := Some n),
        "N begin with the mission of that number, from 0" );
      ( "--after",
        Arg.Set_float seconds,
        "SECONDS that long into the mission, for its picture" );
      ( "--picture",
        Arg.String (fun path -> picture := Some path),
        "FILE save the whole map as a PPM file, and open no window" );
      ( "--view",
        Arg.Int (fun n -> view_of := Some n),
        "N show what guard N sees on it, counted from 1" );
      ( "--settings",
        Arg.Set_string settings,
        "FOLDER keep the settings and the kept games there" );
      ( "--frames",
        Arg.Int (fun n -> frames := Some n),
        "N leave after N frames, and say how fast they were" );
    ]
    (fun path -> folder := Some path)
    usage;
  let outcome =
    match !folder with
    | None -> Error usage
    | Some folder -> (
        let* files = Files.open_ folder in
        match !picture with
        | Some path ->
            let* game =
              Game.load files ~mission:(Option.value !mission ~default:0)
            in
            let game = Game.after !seconds game in
            save
              (Option.fold !view_of ~none:game ~some:(Game.view_of game))
              path
        | None ->
            play files ~folder:!settings ~full:!full ~mission:!mission
              ~frames:!frames)
  in
  match outcome with
  | Ok () -> ()
  | Error message ->
      prerr_endline ("lovat: " ^ message);
      exit 1
