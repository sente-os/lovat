module Canvas = Picture.Canvas
module Kept = Play.Kept

let ( let* ) = Result.bind

type played = { mission : int; screen : Screen.t }

(* What was won, or not, and by whom. *)
type judged = {
  played : played;
  outcome : Play.World.outcome;
  was : int;  (** the player's rank before *)
  since : float;
}

type stage =
  | Menu of Menu.t * played option  (** with the mission that is held *)
  | Watching of { film : Film.t; began : bool; next : Menu.t * played option }
  | Briefed of { mission : int; game : Game.t; briefing : Briefing.t }
  | Playing of played
  | Judged of judged
  | Together of Together.t
  | Told of { lines : string list; next : Menu.t * played option }
      (** why a game together is over *)
  | Reading of { page : int; gone : float; next : Menu.t * played option }
      (** the names of those who made it *)

type t = {
  files : Files.t;
  art : Menu.art;
  home : string;
  user : Play.Users.t;
  folder : string;  (** that user's *)
  speaker : Speaker.t;
  settings : Play.Settings.t;
  stage : stage;
  size : int * int;
  left : bool;
}

let title _ = "Commandos"
let left t = t.left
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
  Menu.make t.art t.settings ~user:t.user
    ~known:(Play.Users.is_known ~home:t.home)
    ~playing:(Option.is_some held) ~saved:(saved t.folder)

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

let make files ~folder:home ~size ~quick =
  let* art = Menu.art files in
  let user = Play.Users.last ~home in
  let folder = Play.Users.folder ~home user in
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
      home;
      user;
      folder;
      speaker;
      settings;
      stage =
        Menu
          ( Menu.make art settings ~user
              ~known:(Play.Users.is_known ~home)
              ~playing:false ~saved:(saved folder),
            None );
      size;
      left = false;
    }
  in
  match quick with
  | Some mission ->
      let* game = Game.load files ~mission in
      Ok (play t ~mission ~briefed:false game)
  | None -> Ok (watch t "H_INTRO.AVI" (menu t None, None))

let sound_as t (settings : Play.Settings.t) =
  Speaker.volume t.speaker
    (float_of_int settings.volume /. float_of_int Play.Settings.loudest)

let with_settings t settings =
  if not (Play.Settings.equal settings t.settings) then (
    sound_as t settings;
    Result.iter_error complain (Play.Settings.save ~folder:t.folder settings));
  { t with settings }

(* With what they chose and earned; one who is new has a folder at once. *)
let become t user =
  let folder = Play.Users.folder ~home:t.home user in
  let settings = Play.Settings.load ~folder in
  sound_as t settings;
  Result.iter_error complain (Play.Users.choose ~home:t.home user);
  Result.iter_error complain (Play.Settings.save ~folder settings);
  to_menu { t with user; folder; settings } None

let again t { mission; screen } =
  play t ~mission ~briefed:true (Game.again (Screen.game screen))

let tell t lines =
  let t = to_menu t None in
  match t.stage with
  | Menu (menu, held) when not (List.is_empty lines) ->
      { t with stage = Told { lines; next = (menu, held) } }
  | Menu _ | Watching _ | Briefed _ | Playing _ | Judged _ | Together _ | Told _
  | Reading _ ->
      t

let meet t = function
  | Ok together ->
      Speaker.tell t.speaker None;
      { t with stage = Together together }
  | Error message -> tell t [ String.uppercase_ascii message ]

let close t =
  (match t.stage with
  | Together together -> Together.close together
  | Menu _ | Watching _ | Briefed _ | Playing _ | Judged _ | Told _ | Reading _
    ->
      ());
  Speaker.close t.speaker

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
  | Become user -> become t user
  | Host ->
      meet t (Together.host t.files t.art ~name:(String.trim t.settings.player))
  | Visit ->
      meet t
        (Together.visit t.files t.art
           ~name:(String.trim t.settings.player)
           t.settings.server)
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

(* Whether another officer is given the mission after that one. *)
let is_passed_over t mission =
  Option.fold (Play.Campaign.next mission) ~none:false ~some:(fun next ->
      Play.Campaign.rank_for next > Play.Settings.rank t.settings)

let judged_on t seconds input ({ played; outcome; was = _; since } as judged) =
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
    | Won when is_training || is_passed_over t played.mission -> to_menu t None
    | Won -> (
        match Play.Campaign.next played.mission with
        | Some mission -> begin_ t mission
        | None -> watch t "H_VICT.AVI" (menu t None, None))
  else { t with stage = Judged { judged with since } }

let ended t played outcome =
  let mission = played.mission in
  let was = Play.Settings.rank t.settings in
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
  { t with stage = Judged { played; outcome; was; since = 0. } }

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
        Screen.after seconds Own input (Screen.prefer screen ~halts ~warns)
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
      | Some Keep, Some _ | (Some Hold | None), (Some _ | None) ->
          { t with stage = Playing played })
  | Judged judged -> judged_on t seconds input judged
  | Together together -> (
      let together, event =
        Together.after seconds input ~settings:t.settings ~folder:t.folder
          together
      in
      (match Together.heard together with
      | Some screen ->
          Speaker.music t.speaker None;
          heard t screen
      | None ->
          if not (Speaker.musical t.speaker) then
            Speaker.music t.speaker (Some (music "MENU")));
      match event with
      | Together.Stays -> { t with stage = Together together }
      | Left lines ->
          Together.close together;
          Speaker.siren t.speaker None;
          tell t lines)
  | Told { next = menu, held; lines = _ } ->
      if wants_on input then { t with stage = Menu (menu, held) } else t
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

(* [%1] and [%2] in those words, each once. *)
let filled words parts =
  match String.split_on_char '%' words with
  | [] -> ""
  | first :: rest ->
      let part text =
        let after = String.sub text 1 (String.length text - 1) in
        match List.assoc_opt text.[0] parts with
        | Some word -> word ^ after
        | None -> "%" ^ text
      in
      String.concat ""
        (first
        :: List.map
             (fun text -> if String.equal text "" then "%" else part text)
             rest)

(* What a mission that was won brings, but for a lesson. *)
let rewards t ~was mission =
  let words = Menu.words t.art in
  let rank n = words (Printf.sprintf "4%03d" n) in
  let now = Play.Settings.rank t.settings in
  let promoted =
    if now > was then
      [ filled (words "4ASC") [ ('1', rank was); ('2', rank now) ] ]
    else [ Printf.sprintf "%s: %s" (words "4X09") (rank now) ]
  in
  let next =
    if is_passed_over t mission then Menu.sentences t.art "NPSE"
    else
      let ( let+ ) value f = Option.fold value ~none:[] ~some:f in
      let+ next = Play.Campaign.next mission in
      let+ word =
        Play.Password.make ~mission:next ~merit:(Play.Settings.merit t.settings)
      in
      List.map
        (fun line -> filled line [ ('s', word) ])
        (Menu.sentences t.art "YPOS")
  in
  promoted @ [ "" ] @ next

let draw_judged t { played; outcome; was; since = _ } =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  Menu.lay_behind t.art canvas;
  let words = Menu.words t.art in
  let x = width / 2 in
  let game = Screen.game played.screen in
  let told =
    match outcome with
    | Lost -> Game.why game
    | Won ->
        [
          Printf.sprintf "%s %d" (words "4X00") (Game.merit game);
          Printf.sprintf "%s %d" (words "4X01") (Play.Settings.merit t.settings);
        ]
        @
        if Play.Campaign.is_training played.mission then []
        else rewards t ~was played.mission
  in
  let pitch = 30 in
  let long = pitch * List.length told in
  (* Higher where all of it has no room below its usual place. *)
  let top = Int.min (height * 2 / 5) (height - long - (3 * pitch)) in
  let foot = Int.max (height * 2 / 3) (top + long + pitch) in
  Menu.title t.art canvas ~x
    ~y:(Int.min (height / 4) (top - 80))
    (words (match outcome with Won -> "MCOM" | Lost -> "GOVE"));
  List.iteri
    (fun n line -> Menu.line t.art canvas ~x ~y:(top + (pitch * n)) line)
    told;
  Menu.line t.art canvas ~x ~y:foot (words "KCON");
  (match outcome with
  | Lost when Option.is_some (Kept.name ~folder:t.folder Quick) ->
      Menu.line t.art canvas ~x ~y:(foot + pitch) (words "3QLD")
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

let draw_told t lines =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  Menu.lay_behind t.art canvas;
  let x = width / 2 in
  Menu.title t.art canvas ~x ~y:20 (Menu.words t.art "MTIT");
  List.iteri
    (fun n line ->
      Menu.line t.art canvas ~x ~y:((height * 2 / 5) + (30 * n)) line)
    (lines @ [ ""; Menu.words t.art "KCON" ]);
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
  | Together together -> Together.draw together
  | Told { lines; next = _ } -> draw_told t lines
  | Reading { page; gone = _; next = _ } -> draw_credits t page
