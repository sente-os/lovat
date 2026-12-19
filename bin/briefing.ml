module Canvas = Picture.Canvas
module View = Picture.View
module Script = Formats.Briefing

let ( let* ) = Result.bind

type sound = Music of string | Tell of string | Film_sound of string | Hush
type going = { towards : int * int; pace : Script.pace; fast : float }
type scaling = { until : float; pace : Script.pace; fast : float }

type t = {
  files : Files.t;
  game : Game.t;
  steps : Script.step list;  (** still to come *)
  waited : float;  (** ticks, for the first of them *)
  size : int * int;
  view : View.t;
  map_shown : bool;
  film : Film.t option;
  pictures : Canvas.t * Canvas.t;  (** the last one, and what comes over it *)
  part : float;  (** how far it has *)
  middle : float * float;  (** of what is seen, on the map *)
  going : going option;
  scaling : scaling option;
  stay : int;  (** what the last thing begun wants of who waits for it *)
}

let ticks_in_a_second = 20.

(* For how many ticks a picture comes up. A guess. *)
let fading = 20.
let own_size = (640, 480)

let black () =
  let width, height = own_size in
  Canvas.create ~width ~height

let load files game ~script ~size =
  let* text = Files.read files ("DATOS/MISIONES/" ^ script) in
  let start = Game.start game in
  let view =
    View.look_at
      (View.make ~map:(Game.width game, Game.height game) ~room:size)
      start
  in
  Ok
    {
      files;
      game;
      steps = Script.of_string text;
      waited = 0.;
      size;
      view;
      map_shown = false;
      film = None;
      pictures = (black (), black ());
      part = 1.;
      middle = (float_of_int (fst start), float_of_int (snd start));
      going = None;
      scaling = None;
      stay = 0;
    }

let over t = List.is_empty t.steps
let complain message = prerr_endline ("commandos: " ^ message)

let picture t name =
  let path = "DATOS/BRIEFING/" ^ name in
  match
    Result.bind (Files.read t.files path) (fun bytes ->
        Result.map_error Formats.Bitmap.error_to_string
          (Formats.Bitmap.of_string bytes))
  with
  | Ok sprite ->
      let canvas = black () in
      Canvas.lay_sprite canvas ~x:0 ~y:0 sprite;
      canvas
  | Error message ->
      complain (path ^ ": " ^ message);
      black ()

let now t =
  let canvas = black () in
  let from, into = t.pictures in
  Canvas.blend canvas from into ~part:t.part;
  canvas

let spot t = function
  | Script.At (x, y) -> Some (x, y)
  | Of name -> Game.place_of t.game name

let looking t (x, y) =
  {
    t with
    middle = (x, y);
    view = View.look_at t.view (Float.to_int x, Float.to_int y);
  }

(* How fast it goes after so many ticks more, with [left] to go: no faster than
   it can still stop. *)
let faster (pace : Script.pace) fast ~left ~ticks =
  Float.min
    (Float.min pace.most (fast +. (pace.gains *. ticks)))
    (Float.max (pace.gains /. 2.) (Float.sqrt (2. *. pace.gains *. left)))

let gone_on t ticks =
  match t.going with
  | None -> t
  | Some { towards = to_x, to_y; pace; fast } ->
      let x, y = t.middle in
      let across = float_of_int to_x -. x and down = float_of_int to_y -. y in
      let left = Float.hypot across down in
      let fast = faster pace fast ~left ~ticks in
      let step = fast *. ticks in
      if left <= step || left < 0.5 then
        { (looking t (float_of_int to_x, float_of_int to_y)) with going = None }
      else
        let part = step /. left in
        {
          (looking t (x +. (across *. part), y +. (down *. part))) with
          going = Some { towards = (to_x, to_y); pace; fast };
        }

let scaled t scale =
  let x, y = t.middle in
  {
    t with
    view =
      View.look_at (View.scaled t.view scale) (Float.to_int x, Float.to_int y);
  }

let scaled_on t ticks =
  match t.scaling with
  | None -> t
  | Some { until; pace; fast } ->
      let scale = View.scale t.view in
      let left = Float.abs (until -. scale) in
      let fast = faster pace fast ~left ~ticks in
      let step = fast *. ticks in
      let next = if until > scale then scale +. step else scale -. step in
      let t' = if left <= step then scaled t until else scaled t next in
      (* The map has its limits, and goes no further than they let it. *)
      let stuck =
        Float.abs (View.scale t'.view -. scale) < Float.min step left /. 2.
      in
      if left <= step || stuck then { t' with scaling = None }
      else { t' with scaling = Some { until; pace; fast } }

(* {1 Its steps} *)

(* What a step does at once, and what is heard. *)
let begun t (step : Script.step) =
  let t = { t with stay = step.stay } in
  match step.act with
  | Film name -> (
      match Film.load t.files name with
      | Ok film ->
          let sound = Film.sound film in
          ( { t with film = Some film },
            Option.fold sound ~none:[] ~some:(fun bytes -> [ Film_sound bytes ])
          )
      | Error message ->
          complain message;
          (t, []))
  | Fade_out -> ({ t with pictures = (now t, black ()); part = 0. }, [])
  | Picture name ->
      ({ t with pictures = (now t, picture t name); part = 0. }, [])
  | Music name -> (t, [ Music ("DATOS/BRIEFING/WAVE/" ^ name) ])
  | Tell { wave; words = _ } -> (t, [ Tell ("DATOS/BRIEFING/WAVE/" ^ wave) ])
  | Map_shown map_shown -> ({ t with map_shown }, [])
  | Look_at place ->
      ( (match spot t place with
        | Some (x, y) -> looking t (float_of_int x, float_of_int y)
        | None -> t),
        [] )
  | Go_to (place, pace) ->
      ( {
          t with
          going =
            Option.map
              (fun towards -> { towards; pace; fast = 0. })
              (spot t place);
        },
        [] )
  | Scale scale -> (scaled t scale, [])
  | Scale_to (until, pace) ->
      ({ t with scaling = Some { until; pace; fast = 0. } }, [])
  | Film_over | Fade_over | Told_over | Go_over | Scale_over | Break -> (t, [])

(* Is what it waits for over? *)
let may_pass t ~telling (step : Script.step) =
  match step.act with
  | Film_over -> Option.is_none t.film
  | Fade_over -> t.part >= 1.
  | Told_over -> not telling
  | Go_over -> Option.is_none t.going
  | Scale_over -> Option.is_none t.scaling
  | Film _ | Fade_out | Picture _ | Music _ | Tell _ | Map_shown _ | Look_at _
  | Go_to _ | Scale _ | Scale_to _ | Break ->
      true

let lingers (step : Script.step) =
  match step.act with
  | Fade_over | Go_over | Scale_over -> true
  | Film_over | Told_over | Film _ | Fade_out | Picture _ | Music _ | Tell _
  | Map_shown _ | Look_at _ | Go_to _ | Scale _ | Scale_to _ | Break ->
      false

let is_tell (step : Script.step) =
  match step.act with
  | Tell _ | Film _ -> true
  | Film_over | Fade_out | Picture _ | Fade_over | Music _ | Told_over
  | Map_shown _ | Look_at _ | Go_to _ | Go_over | Scale _ | Scale_to _
  | Scale_over | Break ->
      false

let rec steps t ~telling sounds =
  match t.steps with
  | step :: rest when may_pass t ~telling step ->
      let wait = step.wait + if lingers step then t.stay else 0 in
      (* The numbers of the pictures are of thousandths of a second; those over
         the map, of ticks. *)
      let wait =
        if step.wait >= 100 then float_of_int step.wait /. 50.
        else float_of_int wait
      in
      if t.waited < wait then (t, sounds)
      else
        let t, more = begun { t with steps = rest; waited = 0. } step in
        steps t ~telling:(telling || is_tell step) (List.rev_append more sounds)
  | _ :: _ -> ({ t with waited = 0. }, sounds)
  | [] -> (t, sounds)

(* To the next place the script has for it, or its end. *)
let skipped t =
  let rec after = function
    | { Script.act = Break; _ } :: rest -> rest
    | _ :: rest -> after rest
    | [] -> []
  in
  {
    t with
    steps = after t.steps;
    film = None;
    going = None;
    scaling = None;
    part = 1.;
    waited = 0.;
  }

let resized t size =
  if fst size = fst t.size && snd size = snd t.size then t
  else { t with size; view = View.in_room t.view size }

let after seconds ~telling (input : Window.input) t =
  let ticks = seconds *. ticks_in_a_second in
  let t = resized t input.size in
  let skips =
    List.exists
      (function
        | Window.Escape | Enter | Char ' ' -> true
        | Char _ | Control _ | F _ | Arrow _ | Tab | Backspace -> false)
      input.typed
  in
  if skips then (skipped t, [ Hush ])
  else
    let film = Option.map (Film.after seconds) t.film in
    let film =
      match film with Some film when Film.over film -> None | film -> film
    in
    let t =
      {
        t with
        film;
        part = Float.min 1. (t.part +. (ticks /. fading));
        waited = t.waited +. ticks;
      }
    in
    let t, sounds = steps (scaled_on (gone_on t ticks) ticks) ~telling [] in
    (t, List.rev sounds)

let draw t =
  let width, height = t.size in
  let canvas = Canvas.create ~width ~height in
  (match t.film with
  | Some film -> Film.draw film canvas
  | None when t.map_shown ->
      let left, top, wide, high = View.seen t.view in
      let seen = Canvas.create ~width:wide ~height:high in
      Game.draw t.game seen ~x:left ~y:top;
      let shown_wide, shown_high = View.shown t.view in
      View.draw t.view seen ~onto:canvas
        ~x:((width - shown_wide) / 2)
        ~y:((height - shown_high) / 2)
  | None ->
      let picture = if t.part >= 1. then snd t.pictures else now t in
      let own_wide, own_high = own_size in
      Canvas.paste_whole canvas ~from:(Canvas.pixels picture) ~width:own_wide
        ~height:own_high
        ~wide:(float_of_int own_wide /. float_of_int own_high));
  canvas
