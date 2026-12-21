module Canvas = Picture.Canvas
module Notebook = Picture.Notebook
module Panel = Picture.Panel
module Panes = Picture.Panes
module View = Picture.View

type page = Notes | Help of int | Paused

type marked = {
  from : int * int;  (** on the map, as the view may move meanwhile *)
  until : int * int;
  on_panel : Panel.part option;  (** where the button went down *)
}

type ask = For_menu | Keep | Take_up | Hold

(* One of several views of the map, while another is the active one. *)
type pane = {
  its_view : View.t;
  its_seen : Canvas.t;
  follows : int option;  (** whom it goes with *)
}

type t = {
  game : Game.t;
  screen : Canvas.t;
  panes : Panes.t;
  active : int;  (** which of them the player plays in *)
  others : (int * pane) list;  (** and the rest, by which each is *)
  seen : Canvas.t;  (** the part of the map that is seen in the active one *)
  view : View.t;
  side : Panel.side;
  notebook : Notebook.t;
  page : page option;
  marked : marked option;
  mouse : (int * int) option;
  rested : float;  (** for how many seconds the mouse has been there *)
  over_for : float;  (** for how many seconds the mission has been over *)
  asks : ask option;  (** what is done in this time *)
  tells : (string * float) option;
      (** words over it, and for how many seconds more *)
  notice : string list;  (** and those that stay *)
  cues : Play.World.cue list;
  said : (string * Play.Voice.line) list;
}

let game t = t.game
let prefer t ~halts ~warns = { t with game = Game.prefer t.game ~halts ~warns }
let cues t = t.cues
let said t = t.said
let seen_out t = t.over_for

(* How near an edge the mouse scrolls from, and how far in a second. *)
let edge = 12
let scroll_speed = 700.

(* How much nearer a zooming key brings the map in a tick. *)
let zoom_step (input : Window.input) =
  match (input.control_held, input.shift_held) with
  | false, false -> 0.1
  | true, false -> 0.02
  | false, true -> 0.25
  | true, true -> 0.4

let ticks_in_a_second = 20.

(* {1 Its size} *)

let size t = (Canvas.width t.screen, Canvas.height t.screen)

let room ~side (width, height) =
  let _, _, wide, high = Panel.room ~width ~height ~side in
  (wide, high)

(* For the part of the map that a view sees. *)
let canvas view =
  let _, _, width, height = View.seen view in
  Canvas.create ~width ~height

(* With the view moved, resized or nearer. *)
let looking t view =
  let _, _, width, height = View.seen view in
  let fits = width = Canvas.width t.seen && height = Canvas.height t.seen in
  { t with view; seen = (if fits then t.seen else canvas view) }

let look_at t place = looking t (View.look_at t.view place)
let middle t = View.middle t.view

let across t =
  let _, _, width, _ = View.seen t.view in
  width

let zoomed t scale = looking t (View.scaled t.view scale)

let largest game =
  let _, _, wide, high =
    Panel.room ~width:(Game.width game) ~height:(Game.height game)
      ~side:Panel.Right
  in
  ((2 * Game.width game) - wide, (2 * Game.height game) - high)

let away game =
  let width, height =
    Option.value (Desk.page_size (Game.desk game)) ~default:(1, 1)
  in
  Notebook.away ~width ~height

let make game ~briefed size =
  let side = Panel.Right in
  let width, height = size in
  let view =
    View.look_at
      (View.make
         ~map:(Game.width game, Game.height game)
         ~room:(room ~side size))
      (Game.start game)
  in
  let page =
    if briefed || Option.is_none (Desk.notes (Game.desk game)) then None
    else Some Notes
  in
  {
    game;
    screen = Canvas.create ~width ~height;
    panes = Panes.one;
    active = 0;
    others = [];
    seen = canvas view;
    view;
    side;
    notebook = away game;
    page;
    marked = None;
    mouse = None;
    rested = 0.;
    over_for = 0.;
    asks = None;
    tells = None;
    notice = [];
    cues = [];
    said = [];
  }

(* {2 Several views} *)

(* Where each one is on the screen. *)
let rooms t =
  let width, height = size t in
  let left, top, width, height = Panel.room ~width ~height ~side:t.side in
  Panes.rooms t.panes ~left ~top ~width ~height

let whole_room t =
  let width, height = size t in
  Panel.room ~width ~height ~side:t.side

let room_of t n =
  Option.value (List.nth_opt (rooms t) n) ~default:(whole_room t)

(* What was in the middle of each stays there. *)
let in_rooms t =
  let fitted n view =
    let _, _, wide, high = room_of t n in
    View.in_room view (wide, high)
  in
  let others =
    List.map
      (fun (n, pane) ->
        let its_view = fitted n pane.its_view in
        (n, { pane with its_view; its_seen = canvas its_view }))
      t.others
  in
  looking { t with others } (fitted t.active t.view)

let divided t key =
  let panes = Panes.pressed key t.panes in
  let pane n =
    match List.assoc_opt n t.others with
    | Some pane -> (n, pane)
    | None ->
        (n, { its_view = t.view; its_seen = canvas t.view; follows = None })
  in
  let numbers = List.init (Panes.count panes) Fun.id in
  let active = if t.active < Panes.count panes then t.active else 0 in
  let others = List.map pane (List.filter (fun n -> n <> active) numbers) in
  in_rooms { t with panes; active; others }

(* The one that was active goes on as it is, without the player. *)
let activate t n =
  match List.assoc_opt n t.others with
  | None -> t
  | Some pane ->
      let left =
        { its_view = t.view; its_seen = t.seen; follows = Game.follows t.game }
      in
      {
        t with
        active = n;
        others = (t.active, left) :: List.remove_assoc n t.others;
        view = pane.its_view;
        seen = pane.its_seen;
        game = Game.following t.game pane.follows;
      }

(* Each of the others that goes with somebody. *)
let others_follow t =
  let follow (n, pane) =
    match Game.followed (Game.following t.game pane.follows) with
    | None -> (n, pane)
    | Some place ->
        let its_view = View.look_at pane.its_view place in
        let _, _, width, height = View.seen its_view in
        let fits =
          width = Canvas.width pane.its_seen
          && height = Canvas.height pane.its_seen
        in
        let its_seen = if fits then pane.its_seen else canvas its_view in
        (n, { pane with its_view; its_seen })
  in
  { t with others = List.map follow t.others }

(* What was in the middle stays there. *)
let resized t new_size =
  let width, height = new_size in
  let old_width, old_height = size t in
  if (width = old_width && height = old_height) || width <= 0 || height <= 0
  then t
  else in_rooms { t with screen = Canvas.create ~width ~height }

let look_along t part = looking t (View.along t.view part)

(* {1 What is where} *)

(* Where the map begins on the screen, in a view; in the middle of its room,
   where it is smaller than that. *)
let begins t n view =
  let left, top, wide, high = room_of t n in
  let shown_wide, shown_high = View.shown view in
  (left + ((wide - shown_wide) / 2), top + ((high - shown_high) / 2))

let map_at t = begins t t.active t.view

(* The view at that place on the screen, if not the active one. *)
let other_at t (x, y) =
  List.find_map
    (fun (n, _) ->
      let left, top, wide, high = room_of t n in
      if x >= left && x < left + wide && y >= top && y < top + high then Some n
      else None)
    t.others

let on_map t (x, y) =
  let across, down = map_at t in
  View.on_map t.view (x - across, y - down)

let panel t =
  let width, height = size t in
  Game.panel t.game
    ~notebook:(Notebook.shown t.notebook)
    ~seen:(View.seen t.view) ~width ~height ~side:t.side

let part_at t (x, y) = Panel.at (panel t) ~x ~y

let on_notebook = function
  | Some (Panel.Corner | Page _) -> true
  | Some (Face _ | Item _ | Lie_down | Stand_up | Help | Camera | Eye | Bare)
  | None ->
      false

(* {1 Keys} *)

let notes t =
  match Desk.notes (Game.desk t.game) with
  | Some _ -> { t with page = Some Notes }
  | None -> t

let help t n =
  match Desk.help (Game.desk t.game) n with
  | Some _ -> { t with page = Some (Help n) }
  | None -> t

let with_game t game = { t with game }

(* As the original does: at once, and not where he is in sight already. *)
let show_led t =
  match Game.led_alone t.game with
  | Some (x, y) ->
      let left, top, width, height = View.seen t.view in
      if x >= left && x < left + width && y >= top && y < top + height then t
      else look_at t (x, y)
  | None -> t

let other_side t =
  let side = match t.side with Panel.Left -> Panel.Right | Right -> Left in
  in_rooms { t with side; notebook = away t.game }

let typed t (key : Window.key) =
  let take things = with_game t (Game.take t.game things) in
  match key with
  | Char 'c' -> with_game t (Game.lie_down t.game)
  | Char 's' -> with_game t (Game.stand_up t.game)
  | Char 'x' -> take [ "IT_CUCHILLO" ]
  | Char 'g' -> take [ "IT_PISTOLA" ]
  | Char 'm' -> take [ "IT_METRALLETA" ]
  | Char 'r' -> take [ "IT_MIRILLA" ]
  | Char 'e' -> take [ "IT_GRANADA" ]
  | Char 'b' -> take [ "IT_BOMBATIEMPO"; "IT_CARTUCHO" ]
  | Char 'a' -> take [ "IT_ACTIVADOR" ]
  | Char 'w' -> take [ "IT_ALICATE" ]
  | Char 'l' -> take [ "IT_JERINGUILLALETAL" ]
  | Char 'u' -> take [ "IT_UNIFORME" ]
  | Char 'j' -> take [ "IT_CEPO"; "IT_ARPON" ]
  | Char 'h' -> take [ "IT_MANO" ]
  | Char 'k' -> take [ "IT_BOTIQUIN" ]
  | Char 't' -> take [ "IT_BALSA" ]
  | Char 'f' -> take [ "IT_CAMUFLARSE" ]
  | Char 'd' -> take [ "IT_TRAJEBUZO"; "IT_INSIGNIA" ]
  | Char 'q' -> take [ "IT_SEGNUELO" ]
  | Char 'i' -> take [ "IT_ACTSENUELOON"; "IT_ACTSENUELOOFF" ]
  | Char 'p' when Game.is_shared t.game -> { t with asks = Some Hold }
  | Char 'p' -> { t with page = Some Paused }
  | Char ('0' .. '9' as digit) ->
      show_led
        (with_game t (Game.lead t.game (Char.code digit - Char.code '0')))
  | Escape -> { t with asks = Some For_menu }
  | Control 's' -> { t with asks = Some Keep }
  | Control 'l' -> { t with asks = Some Take_up }
  | Tab -> other_side t
  | F 1 -> help t 0
  | F ((2 | 3 | 4 | 5 | 6 | 7) as key) -> divided t key
  | Control 'b' -> notes t
  | Char _ | Control _ | Enter | F _ | Arrow _ | Backspace -> t

(* {1 A page over the screen} *)

let page_at t page =
  let width, height = size t in
  ((width - Canvas.width page) / 2, (height - Canvas.height page) / 2)

(* The lines of the help's first page, on it. *)
let first_line = 83
let between_lines = 41.7

let line_at t (x, y) =
  Option.bind
    (Desk.help (Game.desk t.game) 0)
    (fun page ->
      let left, top = page_at t page in
      let line =
        Float.to_int
          (Float.floor (float_of_int (y - top - first_line) /. between_lines))
      in
      if x >= left && x < left + Canvas.width page && line >= 0 && line < 8 then
        Some (line + 1)
      else None)

let on_page t page (input : Window.input) =
  let closed = { t with page = None } in
  let key t (key : Window.key) =
    match (page, key) with
    | Help 0, Char ('1' .. '8' as digit) ->
        help t (Char.code digit - Char.code '0')
    | Help 0, _ -> closed
    | Help _, _ -> help t 0
    | (Notes | Paused), F 1 -> help t 0
    | (Notes | Paused), _ -> closed
  in
  match (input.typed, input.click) with
  | first :: _, _ -> key t first
  | [], None -> t
  | [], Some { at; _ } -> (
      match page with
      | Help 0 -> Option.fold (line_at t at) ~none:closed ~some:(help t)
      | Help _ -> help t 0
      | Notes | Paused -> closed)

(* {1 The mouse} *)

let clicked t ({ at; double; shift; control; alt } : Window.click) =
  match part_at t at with
  | Some Corner -> notes t
  | Some (Page (x, y)) ->
      if Notebook.is_out t.notebook then
        look_at
          (with_game t (Game.stop_following t.game))
          (Desk.on_map (Game.desk t.game) (x, y))
      else { t with notebook = Notebook.pull t.notebook }
  | Some (Face _ as part) when not control ->
      show_led (with_game t (Game.click_panel t.game ~too:false part))
  | Some
      ((Face _ | Item _ | Lie_down | Stand_up | Help | Camera | Eye | Bare) as
       part) ->
      with_game t (Game.click_panel t.game ~too:control part)
  | None when Option.is_some (other_at t at) ->
      Option.fold (other_at t at) ~none:t ~some:(activate t)
  | None ->
      let x, y = on_map t at in
      with_game t
        (if shift then Game.show_view t.game ~x ~y
         else if alt then Game.follow t.game ~x ~y
         else Game.click t.game ~x ~y ~double ~too:control)

(* The sign that the view follows somebody, at the lower left: a knapsack there
   is beside it. *)
let sign t =
  match (Game.followed t.game, Desk.following (Game.desk t.game)) with
  | Some _, Some sign ->
      let left, top, _, high = room_of t t.active in
      let height = top + high in
      let beside =
        match t.side with
        | Panel.Left when left < 116 -> 116
        | Left | Right -> left + 4
      in
      Some (sign, beside, height - Formats.Sprite.height sign - 4)
  | Some _, None | None, (Some _ | None) -> None

let on_sign t (x, y) =
  match sign t with
  | Some (sign, left, top) ->
      left <= x
      && x < left + Formats.Sprite.width sign
      && top <= y
      && y < top + Formats.Sprite.height sign
  | None -> false

let click t (click : Window.click) =
  if on_sign t click.at then with_game t (Game.stop_following t.game)
  else clicked t click

(* A press of the right button that goes no further than this is a click. *)
let still = 4

(* Between two corners, whichever they are. *)
let box (x0, y0) (x1, y1) f =
  f ~left:(Int.min x0 x1) ~top:(Int.min y0 y1) ~right:(Int.max x0 x1)
    ~bottom:(Int.max y0 y1)

let let_go t { from; until; on_panel } =
  let t = { t with marked = None } in
  let x0, y0 = from and x1, y1 = until in
  let is_click = Int.abs (x1 - x0) <= still && Int.abs (y1 - y0) <= still in
  with_game t
    (match on_panel with
    | Some Panel.Eye -> Game.show_no_view (Game.give_up t.game)
    | Some _ -> Game.give_up t.game
    | None ->
        if not is_click then box from until (Game.lead_within t.game)
        else if Game.reaching t.game then Game.give_up t.game
        else Game.put_away t.game)

let mark t (input : Window.input) =
  let here = Option.map (on_map t) input.mouse in
  match (t.marked, here) with
  | Some marked, Some until when input.marking ->
      { t with marked = Some { marked with until } }
  | None, Some here when input.marking ->
      let on_panel = Option.bind input.mouse (part_at t) in
      { t with marked = Some { from = here; until = here; on_panel } }
  | Some _, None when input.marking -> t
  | Some marked, _ -> let_go t marked
  | None, _ -> t

(* {1 Time} *)

let scrolled t seconds (input : Window.input) =
  match Game.followed t.game with
  | Some place -> look_at t place
  | None ->
      let width, height = size t in
      (* What can be clicked on near an edge is not to run away. *)
      let free =
        match Option.bind input.mouse (part_at t) with
        | None | Some Bare -> true
        | Some
            ( Face _ | Item _ | Lie_down | Stand_up | Help | Camera | Eye
            | Corner | Page _ ) ->
            false
      in
      let at side =
        match input.mouse with Some at when free -> side at | _ -> false
      in
      let by back forward =
        let step = scroll_speed *. seconds in
        (if forward then step else 0.) -. if back then step else 0.
      in
      looking t
        (View.move t.view
           ~across:
             (by
                (input.left || at (fun (x, _) -> x < edge))
                (input.right || at (fun (x, _) -> x >= width - edge)))
           ~down:
             (by
                (input.up || at (fun (_, y) -> y < edge))
                (input.down || at (fun (_, y) -> y >= height - edge))))

let nearer t seconds (input : Window.input) =
  let scale = View.scale t.view in
  (* Further away a step is half as long. *)
  let step =
    zoom_step input *. seconds *. ticks_in_a_second
    *. if scale < 1. then 0.5 else 1.
  in
  match input.zoom with
  | Some Normal -> zoomed t 1.
  | Some In -> zoomed t (scale +. step)
  | Some Out -> zoomed t (scale -. step)
  | None -> t

let pointed t seconds (input : Window.input) =
  let same =
    match (t.mouse, input.mouse) with
    | Some (x0, y0), Some (x1, y1) -> x0 = x1 && y0 = y1
    | None, None -> true
    | Some _, None | None, Some _ -> false
  in
  {
    t with
    mouse = input.mouse;
    rested = (if same then t.rested +. seconds else 0.);
  }

type time = Own | Shared of Party.Guest.gone_by option

let game_after seconds time game =
  match time with
  | Own -> Game.after seconds game
  | Shared None -> game
  | Shared (Some { world; cues; said; anew = _; tells = _ }) ->
      Game.goes_on game ~seconds ~world ~cues ~said

let gone_on seconds time (input : Window.input) t =
  match (t.page, time) with
  | Some page, Own ->
      { (on_page t page input) with marked = None; cues = []; said = [] }
  | Some page, Shared _ ->
      let game = game_after seconds time t.game in
      let t = on_page { t with game } page input in
      { t with marked = None; cues = Game.cues game; said = Game.said game }
  | None, _ ->
      let over = on_notebook (Option.bind input.mouse (part_at t)) in
      let t =
        {
          t with
          game = game_after seconds time t.game;
          notebook =
            Notebook.after (seconds *. ticks_in_a_second) ~over t.notebook;
        }
      in
      let t = { t with cues = Game.cues t.game; said = Game.said t.game } in
      let t = List.fold_left typed t input.typed in
      let t = Option.fold input.click ~none:t ~some:(click t) in
      others_follow
        (scrolled (nearer (mark t input) seconds input) seconds input)

let after seconds time (input : Window.input) t =
  let t =
    gone_on seconds time input (pointed (resized t input.size) seconds input)
  in
  let over_for =
    match Game.outcome t.game with
    | Some _ -> t.over_for +. seconds
    | None -> 0.
  in
  let tells =
    Option.bind t.tells (fun (words, left) ->
        if left > seconds then Some (words, left -. seconds) else None)
  in
  ({ t with over_for; tells; asks = None }, t.asks)

let tell t words = { t with tells = Some (words, 1.5) }
let share t ~mine = with_game t (Game.share t.game ~mine)
let notice t notice = { t with notice }

let asked t =
  let game, orders, wants = Game.asked t.game in
  (with_game t game, orders, wants)

(* {1 Drawing it} *)

(* RGB565: all of every colour, and all of its red. *)
let white = 0xffff
let mark_colour = 0xf800

let draw_outcome t outcome =
  let words =
    match (outcome : Play.World.outcome) with
    | Won ->
        Option.value (Game.words t.game "MCOM") ~default:"MISSION COMPLETED"
    | Lost -> Option.value (Game.words t.game "GOVE") ~default:"GAME OVER"
  in
  let width, height = size t in
  let x = width / 2 and y = height / 3 in
  Picture.Words.draw t.screen ~x ~y ~size:5 white words

let lay_pointer t (x, y) = function
  | None -> ()
  | Some (sprite, across, down) ->
      Canvas.lay_sprite t.screen ~x:(x - across) ~y:(y - down) sprite

(* For how long the mouse rests on a thing before it is named. A guess. *)
let rest = 0.5

let name t at =
  let asking = Game.asking t.game in
  match part_at t at with
  | Some part ->
      if asking || t.rested >= rest then Game.name_on_panel t.game part
      else None
  | None ->
      if asking then
        let x, y = on_map t at in
        Game.name_at t.game ~x ~y
      else None

let draw_mouse t at =
  let width, _ = size t in
  Option.iter
    (fun name ->
      let x, y = at in
      Desk.tell (Game.desk t.game) t.screen ~left:0 ~right:width
        (x + 12, y + 34)
        name)
    (name t at);
  lay_pointer t at
    (match part_at t at with
    | Some _ when not (Game.reaching t.game) -> Game.arrow t.game
    | None when Option.is_some (other_at t at) -> Game.arrow t.game
    | Some _ | None ->
        let x, y = on_map t at in
        Game.pointer t.game ~x ~y)

let draw_mark t { from; until; on_panel } =
  let across, down = map_at t in
  let on_screen place =
    let x, y = View.on_screen t.view place in
    (x + across, y + down)
  in
  if Option.is_none on_panel then
    box (on_screen from) (on_screen until) (Canvas.box t.screen mark_colour)

let draw_page t page =
  let show canvas =
    let x, y = page_at t canvas in
    Canvas.paste t.screen ~from:canvas ~x ~y
  in
  let desk = Game.desk t.game in
  match page with
  | Notes -> Option.iter show (Desk.notes desk)
  | Help n -> Option.iter show (Desk.help desk n)
  | Paused ->
      let width, height = size t in
      Picture.Words.draw t.screen ~x:(width / 2) ~y:(height / 3) ~size:4 white
        "GAME PAUSED"

let draw t =
  let filled n view =
    let _, _, wide, high = room_of t n in
    let shown_wide, shown_high = View.shown view in
    wide <= shown_wide && high <= shown_high
  in
  if not (List.is_empty t.others && filled t.active t.view) then
    Canvas.clear t.screen;
  let draw_view n view seen =
    let x, y = begins t n view in
    let left, top, _, _ = View.seen view in
    Game.draw t.game seen ~x:left ~y:top;
    View.draw view seen ~onto:t.screen ~x ~y
  in
  List.iter (fun (n, pane) -> draw_view n pane.its_view pane.its_seen) t.others;
  draw_view t.active t.view t.seen;
  (if not (List.is_empty t.others) then
     let left, top, wide, high = room_of t t.active in
     Canvas.box t.screen mark_colour ~left ~top
       ~right:(left + wide - 1)
       ~bottom:(top + high - 1));
  Option.iter (draw_mark t) t.marked;
  let over = Option.bind t.mouse (part_at t) in
  Panel.draw (panel t) ?over t.screen;
  Option.iter
    (fun (sprite, x, y) -> Canvas.lay_sprite t.screen ~x ~y sprite)
    (sign t);
  Option.iter (draw_outcome t) (Game.outcome t.game);
  Option.iter
    (fun (words, _) ->
      let width, height = size t in
      Picture.Words.draw t.screen ~x:(width / 2) ~y:(height / 3) ~size:3 white
        words)
    t.tells;
  List.iteri
    (fun n words ->
      let width, height = size t in
      Picture.Words.draw t.screen ~x:(width / 2)
        ~y:((height / 4) + (n * 30))
        ~size:2 white words)
    t.notice;
  (match (t.page, t.mouse) with
  | Some page, at ->
      draw_page t page;
      Option.iter (fun at -> lay_pointer t at (Game.arrow t.game)) at
  | None, at -> Option.iter (draw_mouse t) at);
  t.screen
