type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type handle
type t = { handle : handle; width : int; height : int }
type error = Sdl of string

let error_to_string (Sdl message) = message

type raw_input = {
  raw_quit : bool;
  raw_left : bool;
  raw_right : bool;
  raw_up : bool;
  raw_down : bool;
  raw_inside : bool;
  raw_x : int;
  raw_y : int;
  raw_clicks : int;
  raw_click_x : int;
  raw_click_y : int;
  raw_click_shift : bool;
  raw_marking : bool;
  raw_typed : string;
}

type click = { at : int * int; double : bool; shift : bool }

type input = {
  quit : bool;
  left : bool;
  right : bool;
  up : bool;
  down : bool;
  mouse : (int * int) option;
  click : click option;
  marking : bool;
  typed : string;
}

external raw_open : string -> int -> int -> (handle, string) result
  = "commandos_window_open"

external raw_close : handle -> unit = "commandos_window_close"
external raw_input : handle -> raw_input = "commandos_window_input"

external raw_show : handle -> pixels -> int -> int -> (unit, string) result
  = "commandos_window_show"

external seconds : unit -> float = "commandos_window_seconds"

let sdl result = Result.map_error (fun message -> Sdl message) result

let open_ ~title ~width ~height =
  Result.map
    (fun handle -> { handle; width; height })
    (sdl (raw_open title width height))

let close t = raw_close t.handle

let input t =
  let raw = raw_input t.handle in
  {
    quit = raw.raw_quit;
    left = raw.raw_left;
    right = raw.raw_right;
    up = raw.raw_up;
    down = raw.raw_down;
    mouse = (if raw.raw_inside then Some (raw.raw_x, raw.raw_y) else None);
    click =
      (if raw.raw_clicks > 0 then
         Some
           {
             at = (raw.raw_click_x, raw.raw_click_y);
             double = raw.raw_clicks > 1;
             shift = raw.raw_click_shift;
           }
       else None);
    marking = raw.raw_marking;
    typed = raw.raw_typed;
  }

let show t pixels ~picture_width ~x ~y =
  let last = ((y + t.height - 1) * picture_width) + x + t.width - 1 in
  if
    x < 0 || y < 0
    || x + t.width > picture_width
    || last >= Bigarray.Array1.dim pixels
  then invalid_arg "Window.show: outside the picture";
  sdl (raw_show t.handle pixels ((y * picture_width) + x) (picture_width * 2))
