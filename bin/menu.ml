module Canvas = Picture.Canvas
module Banner = Picture.Banner

let ( let* ) = Result.bind

module Kept = Play.Kept

let slots = 8

type request =
  | Play of int
  | Resume
  | Again
  | Save of { slot : int; name : string }
  | Load of Play.Kept.slot
  | Watch of string
  | Credits
  | Become of Play.Users.t
  | Quit

type art = {
  behind : Canvas.t;
  large : Banner.t;
  chosen : Banner.t;
  plain : Banner.t;
  pointer : Formats.Sprite.t option;
  help : Canvas.t list;
  words : Formats.Texts.t;
}

type page =
  | Main
  | New_game
  | Missions
  | Keep
  | Take_up
  | Naming of { slot : int; name : string }
  | Password of string
  | Wrong_password
  | Options
  | Preferences
  | User of string
  | New_user of Play.Users.t
  | Tutorials
  | Theory
  | Training
  | Help of int
  | Sure

type t = {
  art : art;
  settings : Play.Settings.t;
  user : Play.Users.t;
  known : Play.Users.t -> bool;
  playing : bool;
  saved : Kept.slot -> string option;
  pages : page list;  (** those that lead here, the last first *)
  page : page;
  at : int;  (** which line is chosen *)
  mouse : (int * int) option;
  marking : bool;
  size : int * int;
}

type act =
  | Open of page
  | Ask of request
  | Arrive of { mission : int; merit : int }  (** by a password *)
  | Turn of (int -> Play.Settings.t -> Play.Settings.t)
      (** by one to either side, as the arrow keys say *)
  | Back
  | Nothing

(* {1 What it is made of} *)

let canvas_of sprite =
  let width = Formats.Sprite.width sprite in
  let canvas = Canvas.create ~width ~height:(Formats.Sprite.height sprite) in
  Canvas.lay_sprite canvas ~x:0 ~y:0 sprite;
  canvas

let system = "DATOS/RECURSOS/BMPS/SYSTEM/"

let picture files path =
  let* bytes = Files.read files path in
  Result.map canvas_of
    (Result.map_error
       (fun error -> path ^ ": " ^ Formats.Bitmap.error_to_string error)
       (Formats.Bitmap.of_string bytes))

let wad files path =
  let* bytes = Files.read files path in
  Result.map_error
    (fun error -> path ^ ": " ^ Formats.Wad.error_to_string error)
    (Formats.Wad.of_string bytes)

let letters files name =
  Result.map Banner.make (wad files ("DATOS/FONTS/" ^ name ^ ".WAD"))

let art files =
  let* behind = picture files (system ^ "MISC/MENU1024.BMP") in
  let* large = letters files "COMAND2" in
  let* chosen = letters files "COMANDP" in
  let* plain = letters files "SCORE" in
  let* pointers = wad files (system ^ "GLOBAL/CURSORES.WAD") in
  let* words = Files.read files "DATOS/MISIONES/GLOBAL.STR" in
  Ok
    {
      behind;
      large;
      chosen;
      plain;
      pointer = Formats.Wad.find pointers "C_FACA.RLE";
      help =
        List.filter_map
          (fun name ->
            Result.to_option (picture files (system ^ "MISC/" ^ name ^ ".BMP")))
          ("HELPMENU"
          :: List.init 8 (fun n -> Printf.sprintf "HELP%02d" (n + 1)));
      words = Formats.Texts.of_string words;
    }

let words art key = Option.value (Formats.Texts.find art.words key) ~default:key

(* Where it has a stroke and an n, a new line begins. *)
let sentences art key =
  let line n part =
    let part =
      if n > 0 && String.starts_with ~prefix:"n" part then
        String.sub part 1 (String.length part - 1)
      else part
    in
    String.trim (String.concat "" (String.split_on_char '"' part))
  in
  List.filter
    (fun line -> not (String.equal line ""))
    (List.mapi line (String.split_on_char '\\' (words art key)))

let make art settings ~user ~known ~playing ~saved =
  {
    art;
    settings;
    user;
    known;
    playing;
    saved;
    pages = [];
    page = Main;
    at = 0;
    mouse = None;
    marking = false;
    size = (800, 600);
  }

let settings t = t.settings

(* {1 Its pages} *)

let film n = Printf.sprintf "TUT_%d.AVI" n
let mission_name t mission = words t.art (Printf.sprintf "3N%02d" mission)
let slot_name t slot = Option.value (t.saved slot) ~default:(words t.art "USLT")
let turned keep = Turn (fun _ settings -> keep settings)

let title t =
  match t.page with
  | Main -> words t.art "MMEN"
  | New_game -> words t.art "NGAM"
  | Missions -> words t.art "3OTH"
  | Keep | Naming _ -> words t.art "SGAM"
  | Take_up -> words t.art "LGAM"
  | Password _ | Wrong_password -> words t.art "PASS"
  | Options -> words t.art "OPTI"
  | User _ -> words t.art "USER"
  | New_user _ -> words t.art "NUSR"
  | Preferences -> words t.art "3PRE"
  | Tutorials -> words t.art "3TUT"
  | Theory -> words t.art "3WVD"
  | Training -> words t.art "3PTR"
  | Help _ -> words t.art "HELP"
  | Sure -> words t.art "QGAM"

(* A line that can't be chosen now is left out, as a save with nothing to
   save. *)
let lines t =
  let word key act = [ (words t.art key, act) ] in
  let when_ is lines = if is then lines else [] in
  let { Play.Settings.volume; halts; speaks; warns; ambient; merits = _ } =
    t.settings
  in
  let back = word "EXIT" Back in
  List.concat
    (match t.page with
    | Main ->
        [
          when_ t.playing (word "CONT" (Ask Resume));
          word "NGAM" (Open New_game);
          when_ t.playing (word "SGAM" (Open Keep));
          word "LGAM" (Open Take_up);
          word "OPTI" (Open Options);
          word "HELP" (Open (Help 0));
          word "CRED" (Ask Credits);
          word "QGAM" (Open Sure);
        ]
    | New_game ->
        [
          word "SPLA" (Ask (Play Play.Campaign.first));
          word "3TUT" (Open Tutorials);
          when_ t.playing (word "REST" (Ask Again));
          when_
            (Option.is_some (t.saved Kept.Quick))
            (word "3LQS" (Ask (Load Quick)));
          word "3OTH" (Open Missions);
          word "PASS" (Open (Password ""));
          back;
        ]
    | Missions ->
        [
          List.map
            (fun mission -> (mission_name t mission, Ask (Play mission)))
            (Play.Settings.reached t.settings);
          back;
        ]
    | Keep ->
        [
          List.init slots (fun slot ->
              let name = Option.value (t.saved (Kept.Slot slot)) ~default:"" in
              (slot_name t (Kept.Slot slot), Open (Naming { slot; name })));
          back;
        ]
    | Take_up ->
        [
          List.init slots (fun slot ->
              ( slot_name t (Kept.Slot slot),
                if Option.is_some (t.saved (Kept.Slot slot)) then
                  Ask (Load (Kept.Slot slot))
                else Nothing ));
          back;
        ]
    | Naming { slot; name } ->
        [
          [
            ( words t.art "NAME" ^ " " ^ name ^ "_",
              if String.equal (String.trim name) "" then Nothing
              else Ask (Save { slot; name = String.trim name }) );
          ];
          back;
        ]
    | Password word ->
        [
          [
            ( word ^ "_",
              match Play.Password.read word with
              | Some (mission, merit) -> Arrive { mission; merit }
              | None when String.equal word "" -> Nothing
              | None -> Open Wrong_password );
          ];
          back;
        ]
    | Wrong_password -> [ word "3IPS" Back ]
    | User name ->
        [
          List.map (fun line -> (line, Nothing)) (sentences t.art "MEUS");
          [
            ( name ^ "_",
              match Play.Users.named name with
              | Some user when t.known user -> Ask (Become user)
              | Some user -> Open (New_user user)
              | None -> Nothing );
          ];
          word "DEFA" (Ask (Become Play.Users.usual));
          back;
        ]
    | New_user user ->
        [
          List.map (fun line -> (line, Nothing)) (sentences t.art "CUSR");
          word "YES_" (Ask (Become user));
          word "NO__" Back;
        ]
    | Options ->
        [
          (* Not in a mission, which is somebody's. *)
          when_ (not t.playing)
            [
              ( String.trim (words t.art "USER" ^ " " ^ Play.Users.name t.user),
                Open (User "") );
            ];
          [
            ( Printf.sprintf "%s %d" (words t.art "SVOL") volume,
              Turn
                (fun by settings ->
                  {
                    settings with
                    volume =
                      Int.max 0
                        (Int.min Play.Settings.loudest (settings.volume + by));
                  }) );
          ];
          word "3PRE" (Open Preferences);
          back;
        ]
    | Preferences ->
        [
          word
            (if halts then "3LE0" else "3LE1")
            (turned (fun settings -> { settings with halts = not halts }));
          word
            (if speaks then "3VE0" else "3VE1")
            (turned (fun settings -> { settings with speaks = not speaks }));
          word
            (if warns then "3WA0" else "3WA1")
            (turned (fun settings -> { settings with warns = not warns }));
          word
            (if ambient then "3SA0" else "3SA1")
            (turned (fun settings -> { settings with ambient = not ambient }));
          back;
        ]
    | Tutorials ->
        [ word "3WVD" (Open Theory); word "3PTR" (Open Training); back ]
    | Theory ->
        [
          word "3WGT" (Ask (Watch (film 1)));
          List.mapi
            (fun n mission ->
              (mission_name t mission, Ask (Watch (film (n + 2)))))
            Play.Campaign.training;
          back;
        ]
    | Training ->
        [
          List.map
            (fun mission -> (mission_name t mission, Ask (Play mission)))
            Play.Campaign.training;
          back;
        ]
    | Help _ -> []
    | Sure -> [ word "YES_" (Ask Quit); word "NO__" Back ])

(* {1 Where its lines are} *)

let pitch t = Banner.height t.art.chosen + 8
let top t = Banner.height t.art.large + 40

(* Those that have room, round the one that is chosen. *)
let first_shown t count =
  let room = Int.max 1 ((snd t.size - top t - 20) / pitch t) in
  if count <= room then 0
  else Int.max 0 (Int.min (count - room) (t.at - (room / 2)))

let line_top t count n =
  let shown = first_shown t count in
  let free = snd t.size - top t - (Int.min count 99 * pitch t) in
  top t + Int.max 0 (free / 3) + ((n - shown) * pitch t)

let line_under t (x, y) =
  let lines = lines t in
  let count = List.length lines in
  let middle = fst t.size / 2 in
  List.find_index
    (fun (n, (words, _)) ->
      let half = (Banner.width t.art.chosen words / 2) + 10 in
      let from = line_top t count n in
      y >= from && y < from + pitch t && Int.abs (x - middle) <= half)
    (List.mapi (fun n line -> (n, line)) lines)

(* {1 What the player does} *)

(* The line that is written on, where there is one. *)
let first_line t =
  match t.page with
  | User _ -> List.length (sentences t.art "MEUS")
  | New_user _ -> List.length (sentences t.art "CUSR")
  | Main | New_game | Missions | Keep | Take_up | Naming _ | Password _
  | Wrong_password | Options | Preferences | Tutorials | Theory | Training
  | Help _ | Sure ->
      0

let on_page t page =
  let t = { t with page } in
  { t with at = first_line t }

let opened t page = on_page { t with pages = t.page :: t.pages } page

let back t =
  match t.pages with
  | page :: pages -> (on_page { t with pages } page, None)
  | [] -> (t, if t.playing then Some Resume else None)

let done_ t ~by act =
  match act with
  | Open page -> (opened t page, None)
  | Ask request -> (t, Some request)
  | Arrive { mission; merit } ->
      let settings = Play.Settings.arrived t.settings ~mission ~merit in
      ({ t with settings }, Some (Play mission))
  | Turn turn -> ({ t with settings = turn by t.settings }, None)
  | Back -> back t
  | Nothing -> (t, None)

let chosen t = Option.map snd (List.nth_opt (lines t) t.at)

let choose t ~by =
  match chosen t with Some act -> done_ t ~by act | None -> (t, None)

let longest_name = 24
let without_last word = String.sub word 0 (Int.max 0 (String.length word - 1))

let typed t (key : Window.key) =
  let count = List.length (lines t) in
  match (t.page, key) with
  | Help _, Escape -> back t
  | Help 0, Char ('1' .. '8' as n) ->
      (opened t (Help (Char.code n - Char.code '0')), None)
  | Help _, (Char _ | Control _ | F _ | Arrow _ | Enter | Tab | Backspace) ->
      back t
  | Naming { slot; name }, Char c when String.length name < longest_name ->
      let name = name ^ String.make 1 (Char.uppercase_ascii c) in
      ({ t with page = Naming { slot; name }; at = 0 }, None)
  | Naming { slot; name }, Backspace ->
      ({ t with page = Naming { slot; name = without_last name }; at = 0 }, None)
  | Password word, Char c when String.length word < 5 ->
      let word = word ^ String.make 1 (Char.uppercase_ascii c) in
      (on_page t (Password word), None)
  | Password word, Backspace -> (on_page t (Password (without_last word)), None)
  | User name, Char c when String.length name < longest_name ->
      let name = name ^ String.make 1 (Char.uppercase_ascii c) in
      (on_page t (User name), None)
  | User name, Backspace -> (on_page t (User (without_last name)), None)
  | _, Escape -> back t
  | (Sure | New_user _), Char 'n' -> back t
  | (Sure | New_user _), Char 'y' -> choose (on_page t t.page) ~by:1
  | _, Enter -> choose t ~by:1
  | _, Arrow `Down when count > 0 -> ({ t with at = (t.at + 1) mod count }, None)
  | _, Arrow `Up when count > 0 ->
      ({ t with at = (t.at + count - 1) mod count }, None)
  | _, Arrow ((`Left | `Right) as side) -> (
      let by = match side with `Left -> -1 | `Right -> 1 in
      match chosen t with
      | Some (Turn _ as act) -> done_ t ~by act
      | Some (Open _ | Ask _ | Arrive _ | Back | Nothing) | None -> (t, None))
  | _, (Arrow (`Up | `Down) | Char _ | Control _ | F _ | Tab | Backspace) ->
      (t, None)

let clicked t (click : Window.click) =
  match t.page with
  | Help _ -> back t
  | Main | New_game | Missions | Keep | Take_up | Naming _ | Password _
  | Wrong_password | Options | Preferences | User _ | New_user _ | Tutorials
  | Theory | Training | Sure -> (
      match line_under t click.at with
      | Some at ->
          (* On a line that turns, its left half is less. *)
          let by = if fst click.at < fst t.size / 2 then -1 else 1 in
          choose { t with at } ~by
      | None -> (t, None))

let same_place a b = Option.equal (fun (x, y) (x', y') -> x = x' && y = y') a b

let after (input : Window.input) t =
  let moved = not (same_place t.mouse input.mouse) in
  let t = { t with mouse = input.mouse; size = input.size } in
  let t =
    match Option.bind input.mouse (line_under t) with
    | Some at when moved -> { t with at }
    | Some _ | None -> t
  in
  let let_go = t.marking && not input.marking in
  let t = { t with marking = input.marking } in
  let on (t, request) act =
    match request with Some _ -> (t, request) | None -> act t
  in
  let done_ =
    List.fold_left
      (fun done_ key -> on done_ (fun t -> typed t key))
      (t, None) input.typed
  in
  let done_ =
    match input.click with
    | Some click -> on done_ (fun t -> clicked t click)
    | None -> done_
  in
  if let_go then on done_ back else done_

(* {1 Drawing it} *)

(* As large as covers it all, its middle in the middle. *)
let lay_whole picture canvas =
  let width = Canvas.width canvas and height = Canvas.height canvas in
  let wide = Canvas.width picture and high = Canvas.height picture in
  let scale =
    Float.max
      (float_of_int width /. float_of_int wide)
      (float_of_int height /. float_of_int high)
  in
  let places length own =
    Array.init length (fun n ->
        (own / 2)
        + Float.to_int (Float.floor (float_of_int (n - (length / 2)) /. scale)))
  in
  Canvas.paste_picked canvas ~from:picture ~x:0 ~y:0
    ~columns:(places width wide) ~rows:(places height high)

let lay_behind art canvas = lay_whole art.behind canvas

let title_at art canvas ~x ~y words =
  Banner.draw_middle canvas art.large ~x ~y words

let line art canvas ~x ~y words =
  Banner.draw_middle canvas art.plain ~x ~y words

let draw t =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  lay_behind t.art canvas;
  let x = width / 2 in
  (match t.page with
  | Help n ->
      Option.iter
        (fun page ->
          Canvas.paste canvas ~from:page
            ~x:((width - Canvas.width page) / 2)
            ~y:((height - Canvas.height page) / 2))
        (List.nth_opt t.art.help n)
  | Main | New_game | Missions | Keep | Take_up | Naming _ | Password _
  | Wrong_password | Options | Preferences | User _ | New_user _ | Tutorials
  | Theory | Training | Sure ->
      title_at t.art canvas ~x ~y:20 (title t);
      let lines = lines t in
      let count = List.length lines in
      List.iteri
        (fun n (words, _) ->
          let y = line_top t count n in
          if y >= top t && y + pitch t <= height then
            Banner.draw_middle canvas
              (if n = t.at then t.art.chosen else t.art.plain)
              ~x ~y words)
        lines);
  (match (t.mouse, t.art.pointer) with
  | Some (x, y), Some pointer -> Canvas.lay_sprite canvas ~x ~y pointer
  | Some _, None | None, (Some _ | None) -> ());
  canvas

let title = title_at
