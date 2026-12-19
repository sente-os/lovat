module Canvas = Picture.Canvas
module Guest = Party.Guest
module Session = Party.Session
module Message = Party.Message
module Kept = Play.Kept

type page =
  | Players
  | Missions
  | Men  (** who leads whom *)
  | Field  (** the mission itself *)
  | Over of { outcome : Play.World.outcome; lasted : float }

type t = {
  files : Files.t;
  art : Menu.art;
  session : Session.t;
  address : string option;  (** this computer's, for the host to tell *)
  page : page;
  game : (int * Game.t) option;  (** the mission, as it begins *)
  screen : Screen.t option;  (** as it is played *)
  lasted : float;  (** for how many seconds it has been *)
  at : int;
  mouse : (int * int) option;
  marking : bool;
  size : int * int;
  tells : string option;  (** what is wrong with what was asked for *)
}

type event = Stays | Left of string list

let complain message = prerr_endline ("commandos: " ^ message)

let make files art ~address session =
  {
    files;
    art;
    session;
    address;
    page = Players;
    game = None;
    screen = None;
    lasted = 0.;
    at = 0;
    mouse = None;
    marking = false;
    size = (800, 600);
    tells = None;
  }

let host files art ~name =
  Result.map
    (make files art ~address:(Party.Link.own_address ()))
    (Session.host ~name ())

let visit files art ~name address =
  Result.map (make files art ~address:None) (Session.visit ~name address)

let close t = Session.close t.session
let guest t = Session.guest t.session
let heard t = t.screen
let say t message = { t with session = Session.say t.session message }
let open_page t page = { t with page; at = 0; tells = None }

(* {1 The host's part} *)

let begin_ t (settings : Play.Settings.t) ~state =
  {
    t with
    session = Session.begin_ t.session ~halts:settings.halts ~state;
    tells = None;
  }

let men t =
  match (t.screen, t.game) with
  | Some screen, _ -> Game.men_to_lead (Screen.game screen)
  | None, Some (_, game) -> Game.men_to_lead game
  | None, None -> []

let start t settings =
  let cannot key = { t with tells = Some key } in
  match Session.ready t.session ~men:(List.map fst (men t)) with
  | Ok () -> begin_ t settings ~state:None
  | Error Alone -> cannot "RE52"
  | Error Not_all_led -> cannot "RE12"
  | Error Idle -> cannot "RE61"
  | Error Loading -> cannot "RE60"
  | Error Nothing_chosen -> cannot "RE51"

let keep t ~folder screen =
  match (Session.is_host t.session, t.game) with
  | true, Some (mission, _) -> (
      let words = Menu.words t.art in
      let rest = Guest.state (guest t) in
      match
        Kept.save ~folder Together { mission; name = words "MTIT"; rest }
      with
      | Ok () -> Screen.tell screen (words "SGAM")
      | Error message ->
          complain message;
          screen)
  | true, None | false, _ -> screen

let take_up t ~folder settings =
  match (Session.is_host t.session, t.game) with
  | true, Some (mission, _) -> (
      match Kept.load ~folder Together with
      | Ok kept when kept.mission = mission ->
          begin_ t settings ~state:(Some kept.rest)
      | Ok _ -> { t with tells = Some "USLT" }
      | Error message ->
          complain message;
          t)
  | true, None | false, _ -> t

(* {1 The lines of its pages} *)

type act =
  | Open of page
  | Choose of int
  | Lead of { man : int; on : bool }
  | Start
  | Again
  | Leave
  | Nothing

let is_playing t =
  match Guest.stage (guest t) with
  | Playing _ -> true
  | Outside | Refused _ | Gathering | Choosing _ -> false

(* In the original's, a sign marks the key that chooses it. *)
let word t key act =
  let words = Menu.words t.art key in
  (String.concat "" (String.split_on_char '&' words), act)

let told t key =
  List.map (fun words -> (words, Nothing)) (Menu.sentences t.art key)

let players t =
  List.map (fun (_, name) -> (name, Nothing)) (Guest.players (guest t))

let select t = word t "RED1" (Open Missions)

let lines t =
  let when_ is lines = if is then lines else [] in
  let hosts = Session.is_host t.session in
  let leave = word t "RED2" Leave in
  List.concat
    (match (t.page, Guest.stage (guest t)) with
    | _, Outside -> [ told t "RE30"; [ leave ] ]
    | (Players | Field), _ ->
        [
          when_ hosts (select t :: told t "RE37");
          when_ hosts
            (Option.fold t.address ~none:[] ~some:(fun address ->
                 [ (Menu.words t.art "ADDR" ^ " " ^ address, Nothing) ]));
          when_ (not hosts) (told t "RE50");
          players t;
          [ leave ];
        ]
    | Missions, _ ->
        [
          List.map
            (fun mission -> (Menu.mission_name t.art mission, Choose mission))
            Play.Campaign.missions;
          [ word t "EXIT" (Open (if is_playing t then Men else Players)) ];
        ]
    | Men, _ ->
        let mine = Guest.mine (guest t) in
        let man (number, name) =
          let leader = Guest.leader (guest t) number in
          ( Printf.sprintf "%s: %s" name (Option.value leader ~default:"-"),
            if List.exists (Int.equal number) mine then
              Lead { man = number; on = false }
            else if Option.is_none leader then Lead { man = number; on = true }
            else Nothing )
        in
        [
          List.map man (men t);
          (if is_playing t then [ word t "RED4" (Open Field) ]
           else when_ hosts [ word t "RED4" Start ]);
          when_ hosts [ word t "RED5" (Open Missions) ];
          when_ (hosts && is_playing t) [ word t "REST" Again ];
          [ leave ];
        ]
    | Over { outcome; lasted }, _ ->
        let seconds = Float.to_int lasted in
        let why =
          match (outcome, t.screen) with
          | Lost, Some screen -> Game.why (Screen.game screen)
          | Won, _ ->
              [
                Printf.sprintf "%d:%02d:%02d" (seconds / 3600)
                  (seconds / 60 mod 60)
                  (seconds mod 60);
              ]
          | Lost, None -> []
        in
        [
          when_ hosts [ word t "REST" Again; select t ];
          List.map (fun line -> (line, Nothing)) why;
          players t;
          [ leave ];
        ])

let title t =
  Menu.words t.art
    (match t.page with
    | Players | Field -> "RTI1"
    | Missions -> "RTI2"
    | Men -> "RTI3"
    | Over { outcome = Won; _ } -> "MCOM"
    | Over { outcome = Lost; _ } -> "GOVE")

(* {1 What the player does on them} *)

let act t settings = function
  | Open page -> (open_page t page, Stays)
  | Choose mission ->
      ( open_page
          { t with session = Session.choose t.session (Some mission) }
          Players,
        Stays )
  | Lead { man; on } -> (say { t with tells = None } (Lead { man; on }), Stays)
  | Start -> (start t settings, Stays)
  | Again -> (begin_ t settings ~state:None, Stays)
  | Leave -> (t, Left [])
  | Nothing -> (t, Stays)

let back t =
  match t.page with
  | Men when is_playing t -> open_page t Field
  | Missions -> open_page t (if is_playing t then Men else Players)
  | Men | Players | Field | Over _ -> t

let key settings (t, event) (key : Window.key) =
  let lines = lines t in
  let count = List.length lines in
  match (event, key) with
  | Left _, _ -> (t, event)
  | Stays, Escape -> (back t, Stays)
  | Stays, Enter ->
      Option.fold (List.nth_opt lines t.at) ~none:(t, Stays)
        ~some:(fun (_, does) -> act t settings does)
  | Stays, Arrow `Down -> ({ t with at = (t.at + 1) mod count }, Stays)
  | Stays, Arrow `Up -> ({ t with at = (t.at + count - 1) mod count }, Stays)
  | Stays, (Arrow (`Left | `Right) | Char _ | Control _ | F _ | Tab | Backspace)
    ->
      (t, Stays)

let on_page (input : Window.input) settings t =
  let under at =
    Choices.under (Menu.look t.art) ~size:t.size ~at:t.at
      (List.map fst (lines t))
      at
  in
  let moved =
    not
      (Option.equal
         (fun (x, y) (x', y') -> x = x' && y = y')
         t.mouse input.mouse)
  in
  let t =
    match Option.bind input.mouse under with
    | Some at when moved -> { t with at }
    | Some _ | None -> t
  in
  let let_go = t.marking && not input.marking in
  let t = { t with mouse = input.mouse; marking = input.marking } in
  let t = if let_go then back t else t in
  match input.click with
  | Some { at; _ } -> (
      let chosen =
        Option.bind (under at) (fun n ->
            Option.map (fun (_, does) -> (n, does)) (List.nth_opt (lines t) n))
      in
      match chosen with
      | Some (at, does) -> act { t with at } settings does
      | None -> (t, Stays))
  | None -> List.fold_left (key settings) (t, Stays) input.typed

(* {1 The mission} *)

let load t mission =
  match Game.load t.files ~mission with
  | Error message -> (t, Left [ message ])
  | Ok game ->
      let session = Session.loaded t.session (Game.start_world game) in
      let page =
        match t.page with
        | Missions -> Missions
        | Players | Men | Field | Over _ -> Men
      in
      ( open_page
          { t with session; game = Some (mission, game); screen = None }
          page,
        Stays )

(* What all wait for. *)
let notice t =
  let words = Menu.words t.art in
  let guest = guest t in
  let orphans =
    let men = men t in
    List.filter_map (fun man -> List.assoc_opt man men) (Guest.orphans guest)
  in
  match (Guest.held guest, Guest.waits_for guest, orphans) with
  | Some name, _, _ -> [ words "RE10"; name ]
  | None, (_ :: _ as names), _ -> words "RE60" :: names
  | None, [], (_ :: _ as men) -> words "RE12" :: men
  | None, [], [] -> []

(* Nothing is done in it while another page is open. *)
let idle (input : Window.input) =
  {
    input with
    left = false;
    right = false;
    up = false;
    down = false;
    zoom = None;
    mouse = None;
    click = None;
    marking = false;
    typed = [];
  }

let orders_sent t screen =
  let screen, orders, wants = Screen.asked screen in
  let t = List.fold_left (fun t order -> say t (Order order)) t orders in
  let t =
    match wants with
    | Some man when Option.is_none (Guest.leader (guest t) man) ->
        say t (Lead { man; on = true })
    | Some _ | None -> t
  in
  (t, screen)

(* How long the mission is seen after it is over, as where one plays alone. *)
let afterwards = 4.

let play seconds input (settings : Play.Settings.t) ~folder t gone =
  let began =
    match gone with Some { Guest.anew; _ } -> anew | None -> false
  in
  let t =
    match (began, t.game) with
    | true, Some (_, game) ->
        let shared = Game.share game ~mine:(Guest.mine (guest t)) in
        let screen = Screen.make shared ~briefed:false t.size in
        open_page { t with screen = Some screen; lasted = 0. } Field
    | true, None | false, _ -> t
  in
  match t.screen with
  | None -> t
  | Some screen -> (
      let on_field =
        match t.page with
        | Field -> true
        | Players | Missions | Men | Over _ -> false
      in
      let screen =
        Screen.notice
          (Screen.prefer
             (Screen.share screen ~mine:(Guest.mine (guest t)))
             ~halts:settings.halts ~warns:settings.warns)
          (notice t)
      in
      let screen, asks =
        Screen.after seconds (Shared gone)
          (if on_field then input else idle input)
          screen
      in
      let t, screen = orders_sent t screen in
      let outcome = Game.outcome (Screen.game screen) in
      let lasted =
        if Option.is_none outcome && List.is_empty (notice t) then
          t.lasted +. seconds
        else t.lasted
      in
      let t = { t with screen = Some screen; lasted } in
      match (asks, outcome) with
      | Some For_menu, _ -> open_page t Men
      | Some Take_up, _ -> take_up t ~folder settings
      | Some Keep, None -> { t with screen = Some (keep t ~folder screen) }
      | Some Hold, None -> say t Hold
      | (Some (Keep | Hold) | None), Some outcome
        when on_field && Screen.seen_out screen >= afterwards ->
          open_page t (Over { outcome; lasted })
      | (Some (Keep | Hold) | None), (Some _ | None) -> t)

(* {1 Time} *)

let why_refused t (why : Message.refusal) =
  Menu.sentences t.art
    (match why with
    | Started -> "RE35"
    | Full -> "RE41"
    | Name_in_use -> "RE42"
    | Other_version -> "RE43"
    | Too_slow -> "RE62")

let after seconds (input : Window.input) ~settings ~folder t =
  let was_let_in =
    match Guest.stage (guest t) with
    | Outside -> false
    | Refused _ | Gathering | Choosing _ | Playing _ -> true
  in
  let session, gone =
    Session.after t.session (seconds *. Game.ticks_in_a_second)
  in
  let t = { t with session; size = input.size } in
  match (Guest.stage (guest t), Guest.to_load (guest t)) with
  | Refused why, _ -> (t, Left (why_refused t why))
  | (Outside | Gathering | Choosing _ | Playing _), _
    when Session.is_lost session ->
      (t, Left (Menu.sentences t.art (if was_let_in then "RE38" else "RE32")))
  | (Outside | Gathering | Choosing _ | Playing _), Some mission ->
      load t mission
  | (Outside | Gathering | Choosing _ | Playing _), None -> (
      let t = play seconds input settings ~folder t gone in
      match t.page with
      | Field -> (t, Stays)
      | Players | Missions | Men | Over _ -> on_page input settings t)

(* {1 Drawing it} *)

let draw_page t =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  let look = Menu.look t.art in
  Choices.lay_behind look canvas;
  Choices.lay look canvas ~title:(title t) ~at:t.at (List.map fst (lines t));
  Option.iter
    (fun key ->
      Choices.line look canvas ~x:(width / 2) ~y:(height - 50)
        (Menu.words t.art key))
    t.tells;
  Choices.lay_pointer look canvas t.mouse;
  canvas

let draw t =
  match (t.page, t.screen) with
  | Field, Some screen -> Screen.draw screen
  | Field, None | (Players | Missions | Men | Over _), _ -> draw_page t
