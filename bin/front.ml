module Canvas = Picture.Canvas
module Kept = Play.Kept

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

(* As they are when the menu opens, which draws them all the time. *)
let saved folder =
  let name slot = (slot, Kept.name ~folder slot) in
  let names =
    List.map name
      (Kept.Quick :: List.init Menu.slots (fun slot -> Kept.Slot slot))
  in
  fun slot -> Option.join (List.assoc_opt slot names)

let menu t held =
  Menu.make t.art t.settings ~playing:(Option.is_some held)
    ~saved:(saved t.folder)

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
      stage =
        Menu (Menu.make art settings ~playing:false ~saved:(saved folder), None);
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

(* {1 Kept games} *)

let keep t slot ~name { mission; screen } =
  Kept.save ~folder:t.folder slot
    { mission; name; rest = Game.write (Screen.game screen) }

(* [held] is the mission it is taken up from, whose pictures may serve again. *)
let take_up t slot held =
  let game =
    let* kept = Kept.load ~folder:t.folder slot in
    let* game =
      match held with
      | Some { mission; screen } when mission = kept.mission ->
          Ok (Screen.game screen)
      | Some _ | None -> Game.load t.files ~mission:kept.mission
    in
    let* game =
      Option.to_result (Game.read kept.rest game)
        ~none:"the kept game is of another mission, or damaged"
    in
    Ok (kept.mission, game)
  in
  match game with
  | Ok (mission, game) ->
      Speaker.music t.speaker None;
      Some (play t ~mission ~briefed:true game)
  | Error message ->
      complain message;
      None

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
  | Save { slot; name } ->
      Option.iter
        (fun played ->
          Result.iter_error complain (keep t (Kept.Slot slot) ~name played))
        held;
      to_menu t held
  | Load slot -> Option.value (take_up t slot held) ~default:t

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
    | Lost
      when List.exists
             (function
               | Window.Char 'q' -> true
               | Char _ | Control _ | F _ | Arrow _ | Enter | Tab | Backspace
               | Escape ->
                   false)
             input.typed ->
        Option.value (take_up t Quick (Some played)) ~default:(again t played)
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
    ~width:(Screen.across screen);
  Speaker.siren t.speaker (Game.siren (Screen.game screen))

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
      let screen, asks =
        let { Play.Settings.halts; warns; _ } = t.settings in
        Screen.after seconds input (Screen.prefer screen ~halts ~warns)
      in
      heard t screen;
      let played = { mission; screen } in
      let words = Menu.words t.art in
      match (asks, Game.outcome (Screen.game screen)) with
      | Some For_menu, _ -> to_menu t (Some played)
      | Some Take_up, _ ->
          Option.value
            (take_up t Quick (Some played))
            ~default:{ t with stage = Playing played }
      | None, Some outcome when Screen.seen_out screen >= afterwards ->
          ended t played outcome
      | Some Keep, None ->
          let screen =
            match keep t Quick ~name:(words "3LQS") played with
            | Ok () -> Screen.tell screen (words "SGAM")
            | Error message ->
                complain message;
                screen
          in
          { t with stage = Playing { played with screen } }
      | Some Keep, Some _ | None, (Some _ | None) ->
          { t with stage = Playing played })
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
  (match outcome with
  | Lost when Option.is_some (Kept.name ~folder:t.folder Quick) ->
      Menu.line t.art canvas ~x ~y:((height * 2 / 3) + 30) (words "3QLD")
  | Lost | Won -> ());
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
