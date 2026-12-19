module Canvas = Picture.Canvas

let ( let* ) = Result.bind

type played = { mission : int; screen : Screen.t }

(* What was won, or not, and by whom. *)
type judged = { played : played; outcome : Play.World.outcome; since : float }

type stage =
  | Menu of Menu.t * played option  (** with the mission that is held *)
  | Watching of { film : Film.t; began : bool; next : Menu.t * played option }
  | Briefed of { mission : int; game : Game.t; briefing : Briefing.t }
  | Playing of played
  | Judged of judged
  | Reading of { page : int; gone : float; next : Menu.t * played option }
      (** the names of those who made it *)

type t = {
  files : Files.t;
  art : Menu.art;
  folder : string;
  speaker : Speaker.t;
  settings : Play.Settings.t;
  stage : stage;
  size : int * int;
  left : bool;
}

let title _ = "Commandos"
let left t = t.left
let close t = Speaker.close t.speaker
let complain message = prerr_endline ("commandos: " ^ message)
let music name = "DATOS/MUSICA/" ^ name ^ ".WAV"

(* Nothing is kept yet. *)
let saved _ = None

let menu t held =
  Menu.make t.art t.settings ~playing:(Option.is_some held) ~saved

let to_menu t held =
  Speaker.tell t.speaker None;
  Speaker.music t.speaker (Some (music "MENU"));
  { t with stage = Menu (menu t held, held) }

let watch t name next =
  match Film.load t.files name with
  | Ok film ->
      Speaker.music t.speaker None;
      { t with stage = Watching { film; began = false; next } }
  | Error message ->
      complain message;
      let menu, held = next in
      { t with stage = Menu (menu, held) }

let play t ~mission ~briefed game =
  Speaker.tell t.speaker None;
  Speaker.music t.speaker None;
  let screen = Screen.make game ~briefed t.size in
  { t with stage = Playing { mission; screen } }

(* From its briefing on, where it has one. *)
let begin_ t mission =
  match Game.load t.files ~mission with
  | Error message ->
      complain message;
      to_menu t None
  | Ok game -> (
      match
        Option.map
          (fun script -> Briefing.load t.files game ~script ~size:t.size)
          (Game.intro game)
      with
      | Some (Ok briefing) ->
          Speaker.music t.speaker None;
          { t with stage = Briefed { mission; game; briefing } }
      | Some (Error message) ->
          complain message;
          play t ~mission ~briefed:false game
      | None -> play t ~mission ~briefed:false game)

let make files ~folder ~size ~quick =
  let* art = Menu.art files in
  let settings = Play.Settings.load ~folder in
  let speaker =
    Speaker.open_ files
      ~volume:
        (float_of_int settings.volume /. float_of_int Play.Settings.loudest)
  in
  let t =
    {
      files;
      art;
      folder;
      speaker;
      settings;
      stage = Menu (Menu.make art settings ~playing:false ~saved, None);
      size;
      left = false;
    }
  in
  match quick with
  | Some mission ->
      let* game = Game.load files ~mission in
      Ok (play t ~mission ~briefed:false game)
  | None -> Ok (watch t "H_INTRO.AVI" (menu t None, None))

let with_settings t settings =
  if settings <> t.settings then (
    Speaker.volume t.speaker
      (float_of_int settings.Play.Settings.volume
      /. float_of_int Play.Settings.loudest);
    Result.iter_error complain (Play.Settings.save ~folder:t.folder settings));
  { t with settings }

let again t { mission; screen } =
  play t ~mission ~briefed:true (Game.again (Screen.game screen))

let asked t menu held = function
  | Menu.Play mission -> begin_ t mission
  | Resume -> (
      match held with
      | Some played ->
          Speaker.music t.speaker None;
          { t with stage = Playing played }
      | None -> t)
  | Again -> Option.fold held ~none:t ~some:(again t)
  | Watch name -> watch t name (menu, held)
  | Credits ->
      Speaker.music t.speaker (Some (music "CREDITOS"));
      { t with stage = Reading { page = 0; gone = 0.; next = (menu, held) } }
  | Quit -> { t with left = true }
  | Save _ | Load _ -> t

(* Any key that is not for something else. *)
let wants_on (input : Window.input) =
  (not (List.is_empty input.typed)) || Option.is_some input.click

(* {1 What was earned} *)

(* For how many seconds the mission is seen after it is over. *)
let afterwards = 4.

let judged_on t seconds input ({ played; outcome; since } as judged) =
  let since = since +. seconds in
  let is_training = Play.Campaign.is_training played.mission in
  if since > 1. && wants_on input then
    match outcome with
    | Lost -> again t played
    | Won when is_training -> to_menu t None
    | Won -> (
        match Play.Campaign.next played.mission with
        | Some mission -> begin_ t mission
        | None -> watch t "H_VICT.AVI" (menu t None, None))
  else { t with stage = Judged { judged with since } }

let ended t played outcome =
  let mission = played.mission in
  let t =
    match (outcome : Play.World.outcome) with
    | Won ->
        with_settings t
          (Play.Settings.won t.settings ~mission
             ~merit:(Game.merit (Screen.game played.screen)))
    | Lost -> t
  in
  Speaker.music t.speaker
    (Some
       (music
          (Printf.sprintf "%s%d"
             (match outcome with Won -> "FELIZ" | Lost -> "FRACASO")
             ((mission mod 3) + 1))));
  { t with stage = Judged { played; outcome; since = 0. } }

(* {1 Time} *)

let heard t screen =
  let x, y = Screen.middle screen in
  if t.settings.speaks then Speaker.say t.speaker (Screen.said screen);
  Speaker.play t.speaker (Screen.cues screen) ~x ~y
    ~width:(Screen.across screen)

let credits = 25

(* For how many seconds each page of them is shown. A guess. *)
let page_lasts = 5.

let after seconds (input : Window.input) t =
  let t = { t with size = input.size } in
  match t.stage with
  | Menu (menu, held) -> (
      if not (Speaker.musical t.speaker) then
        Speaker.music t.speaker (Some (music "MENU"));
      let menu, request = Menu.after input menu in
      let t =
        with_settings { t with stage = Menu (menu, held) } (Menu.settings menu)
      in
      match request with Some request -> asked t menu held request | None -> t)
  | Watching { film; began; next } ->
      if not began then (
        Speaker.tell_bytes t.speaker (Film.sound film);
        { t with stage = Watching { film; began = true; next } })
      else
        let film = Film.after seconds film in
        if Film.over film || wants_on input then (
          Speaker.tell t.speaker None;
          let menu, held = next in
          { t with stage = Menu (menu, held) })
        else { t with stage = Watching { film; began; next } }
  | Briefed { mission; game; briefing } ->
      let briefing, sounds =
        Briefing.after seconds
          ~telling:(Speaker.telling t.speaker)
          input briefing
      in
      List.iter
        (function
          | Briefing.Music path -> Speaker.music t.speaker (Some path)
          | Tell path -> Speaker.tell t.speaker (Some path)
          | Film_sound bytes -> Speaker.tell_bytes t.speaker (Some bytes)
          | Hush -> Speaker.tell t.speaker None)
        sounds;
      if Briefing.over briefing then play t ~mission ~briefed:true game
      else { t with stage = Briefed { mission; game; briefing } }
  | Playing { mission; screen } -> (
      let screen, wants_menu = Screen.after seconds input screen in
      heard t screen;
      let played = { mission; screen } in
      match Game.outcome (Screen.game screen) with
      | _ when wants_menu -> to_menu t (Some played)
      | Some outcome when Screen.seen_out screen >= afterwards ->
          ended t played outcome
      | Some _ | None -> { t with stage = Playing played })
  | Judged judged -> judged_on t seconds input judged
  | Reading { page; gone; next } ->
      let gone = gone +. seconds in
      let skips =
        List.exists
          (function
            | Window.Escape -> true
            | Char _ | Control _ | F _ | Arrow _ | Enter | Tab | Backspace ->
                false)
          input.typed
      in
      let page, gone =
        if gone >= page_lasts || wants_on input then (page + 1, 0.)
        else (page, gone)
      in
      if page >= credits || skips then (
        let menu, held = next in
        Speaker.music t.speaker None;
        { t with stage = Menu (menu, held) })
      else { t with stage = Reading { page; gone; next } }

(* {1 Drawing it} *)

let draw_judged t { played; outcome; since = _ } =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  Menu.lay_behind t.art canvas;
  let words = Menu.words t.art in
  let x = width / 2 in
  Menu.title t.art canvas ~x ~y:(height / 4)
    (words (match outcome with Won -> "MCOM" | Lost -> "GOVE"));
  let game = Screen.game played.screen in
  let told =
    match outcome with
    | Lost -> Game.why game
    | Won ->
        [
          Printf.sprintf "%s %d" (words "4X00") (Game.merit game);
          Printf.sprintf "%s %d" (words "4X01") (Play.Settings.merit t.settings);
        ]
  in
  List.iteri
    (fun n line ->
      Menu.line t.art canvas ~x ~y:((height * 2 / 5) + (30 * n)) line)
    told;
  Menu.line t.art canvas ~x ~y:(height * 2 / 3) (words "KCON");
  canvas

let draw_credits t page =
  let picture name =
    match
      Result.bind
        (Files.read t.files ("DATOS/CREDITOS/" ^ name ^ ".PCX"))
        (fun bytes ->
          Result.map_error Formats.Pcx.error_to_string
            (Formats.Pcx.of_string bytes))
    with
    | Ok sprite -> Some sprite
    | Error message ->
        complain message;
        None
  in
  (* Their own size: the names are on a strip over the photograph's foot. *)
  let own_wide = 800 and own_high = 600 in
  let own = Canvas.create ~width:own_wide ~height:own_high in
  Option.iter (Canvas.lay_sprite own ~x:0 ~y:0) (picture "FOTOC");
  Option.iter
    (fun names ->
      Canvas.lay_sprite own ~x:0
        ~y:(own_high - Formats.Sprite.height names)
        names)
    (picture (Printf.sprintf "CR%03d" (page + 1)));
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  Canvas.paste_whole canvas ~from:(Canvas.pixels own) ~width:own_wide
    ~height:own_high
    ~wide:(float_of_int own_wide /. float_of_int own_high);
  canvas

let draw t =
  match t.stage with
  | Menu (menu, _) -> Menu.draw menu
  | Watching { film; began = _; next = _ } ->
      let width, height = t.size in
      let canvas = Canvas.create ~width ~height in
      Film.draw film canvas;
      canvas
  | Briefed { briefing; mission = _; game = _ } -> Briefing.draw briefing
  | Playing { screen; mission = _ } -> Screen.draw screen
  | Judged judged -> draw_judged t judged
  | Reading { page; gone = _; next = _ } -> draw_credits t page
