module Canvas = Picture.Canvas

let ( let* ) = Result.bind

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | contents -> Ok contents
  | exception Sys_error message -> Error message

let in_archive archive path =
  Option.to_result
    ~none:(Printf.sprintf "the game's archive has no %s" path)
    (Formats.Archive.find archive path)

(* The demo's archive is named in small letters, the game's in capitals. *)
let archive_path folder =
  let named name = Filename.concat folder name in
  if Sys.file_exists (named "wargame.dir") then named "wargame.dir"
  else named "WARGAME.DIR"

let map ~folder ~mission =
  let* bytes = read (archive_path folder) in
  let* archive =
    Result.map_error Formats.Archive.error_to_string
      (Formats.Archive.of_string bytes)
  in
  let* volumes =
    in_archive archive (Printf.sprintf "DATOS/MISIONES/MAPA%04d.VOL" mission)
  in
  let* volumes =
    Result.map_error Formats.Volumes.error_to_string
      (Formats.Volumes.of_string volumes)
  in
  let pictures =
    Printf.sprintf "DATOS/RECURSOS/BMPS/MAP/FASE%04d.WAD" mission
  in
  let* wad =
    match Formats.Archive.find archive pictures with
    | Some wad -> Ok wad
    | None -> read (Filename.concat folder pictures)
  in
  let* wad =
    Result.map_error Formats.Wad.error_to_string (Formats.Wad.of_string wad)
  in
  Result.map_error
    (fun (`No_picture name) ->
      Printf.sprintf "the map's picture %s is missing" name)
    (Picture.Map.draw volumes wad)

let view_width = 800
let view_height = 600

(* How near an edge the mouse scrolls from, and how far in a second. *)
let edge = 12
let scroll_speed = 700.
let within ~low ~high n = Float.max low (Float.min high n)

(* Moves the view until the window is closed, or for [frames] frames, over the
   map and back, and says how fast they were. *)
let view canvas ~frames =
  let width = Int.min view_width (Canvas.width canvas) in
  let height = Int.min view_height (Canvas.height canvas) in
  let sdl result = Result.map_error Window.error_to_string result in
  let* window = sdl (Window.open_ ~title:"Commandos" ~width ~height) in
  let furthest_x = float_of_int (Canvas.width canvas - width) in
  let furthest_y = float_of_int (Canvas.height canvas - height) in
  let began = Window.seconds () in
  let rec frame ~x ~y ~count ~last ~slowest =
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
      let* () =
        sdl
          (Window.show window (Canvas.pixels canvas)
             ~picture_width:(Canvas.width canvas) ~x:(int_of_float x)
             ~y:(int_of_float y))
      in
      frame ~x ~y ~count:(count + 1) ~last:now ~slowest
  in
  Fun.protect
    ~finally:(fun () -> Window.close window)
    (fun () -> frame ~x:0. ~y:0. ~count:0 ~last:began ~slowest:0.)

let save canvas path =
  match
    Out_channel.with_open_bin path (fun channel ->
        Out_channel.output_string channel (Canvas.to_ppm canvas))
  with
  | () -> Ok ()
  | exception Sys_error message -> Error message

let usage =
  "commandos <the game's folder> [--mission N] [--picture FILE.ppm | --frames \
   N]"

let () =
  let folder = ref None in
  let mission = ref 0 in
  let picture = ref None in
  let frames = ref None in
  Arg.parse
    [
      ("--mission", Arg.Set_int mission, "N the mission's number, from 0");
      ( "--picture",
        Arg.String (fun path -> picture := Some path),
        "FILE save the whole map as a PPM file, and open no window" );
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
        let* canvas = map ~folder ~mission:!mission in
        match !picture with
        | Some path -> save canvas path
        | None -> view canvas ~frames:!frames)
  in
  match outcome with
  | Ok () -> ()
  | Error message ->
      prerr_endline ("commandos: " ^ message);
      exit 1
