type pixels =
  (int, Bigarray.int16_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type handle
type t = handle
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
  raw_click_control : bool;
  raw_click_alt : bool;
  raw_marking : bool;
  raw_typed : string;
  raw_width : int;
  raw_height : int;
  raw_normal : bool;
  raw_in : bool;
  raw_out : bool;
  raw_shift : bool;
  raw_control : bool;
}

type click = {
  at : int * int;
  double : bool;
  shift : bool;
  control : bool;
  alt : bool;
}

type key =
  | Char of char
  | Control of char
  | F of int
  | Arrow of [ `Up | `Down | `Left | `Right ]
  | Enter
  | Escape
  | Tab
  | Backspace

type zoom = In | Out | Normal

type input = {
  quit : bool;
  left : bool;
  right : bool;
  up : bool;
  down : bool;
  zoom : zoom option;
  shift_held : bool;
  control_held : bool;
  mouse : (int * int) option;
  click : click option;
  marking : bool;
  typed : key list;
  size : int * int;
}

external raw_open :
  string ->
  bool ->
  int * int ->
  int * int ->
  int * int ->
  (handle, string) result = "commandos_window_open"

external raw_close : handle -> unit = "commandos_window_close"
external raw_input : handle -> raw_input = "commandos_window_input"

external raw_show : handle -> pixels -> int -> int -> (unit, string) result
  = "commandos_window_show"

external seconds : unit -> float = "commandos_window_seconds"

let sdl result = Result.map_error (fun message -> Sdl message) result

let open_ ~title ~full ~smallest ~largest size =
  sdl (raw_open title full size smallest largest)

let close = raw_close

(* As window_stubs.c writes them: a capital for a letter with Control. *)
let key = function
  | '\n' -> Some Enter
  | '\027' -> Some Escape
  | '\t' -> Some Tab
  | '\b' -> Some Backspace
  | '\001' -> Some (Arrow `Up)
  | '\002' -> Some (Arrow `Down)
  | '\003' -> Some (Arrow `Left)
  | '\004' -> Some (Arrow `Right)
  | '\016' .. '\026' as key -> Some (F (Char.code key - 15))
  | 'A' .. 'Z' as letter -> Some (Control (Char.lowercase_ascii letter))
  | ('a' .. 'z' | '0' .. '9' | ' ' | '-' | '.') as typed -> Some (Char typed)
  | _ -> None

let input t =
  let raw = raw_input t in
  {
    quit = raw.raw_quit;
    left = raw.raw_left;
    right = raw.raw_right;
    up = raw.raw_up;
    down = raw.raw_down;
    zoom =
      (if raw.raw_normal then Some Normal
       else if raw.raw_in then Some In
       else if raw.raw_out then Some Out
       else None);
    shift_held = raw.raw_shift;
    control_held = raw.raw_control;
    mouse = (if raw.raw_inside then Some (raw.raw_x, raw.raw_y) else None);
    click =
      (if raw.raw_clicks > 0 then
         Some
           {
             at = (raw.raw_click_x, raw.raw_click_y);
             double = raw.raw_clicks > 1;
             shift = raw.raw_click_shift;
             control = raw.raw_click_control;
             alt = raw.raw_click_alt;
           }
       else None);
    marking = raw.raw_marking;
    typed = List.filter_map key (List.of_seq (String.to_seq raw.raw_typed));
    size = (raw.raw_width, raw.raw_height);
  }

let show t pixels ~width ~height =
  if width <= 0 || height <= 0 || width * height > Bigarray.Array1.dim pixels
  then invalid_arg "Window.show: not so many pixels";
  sdl (raw_show t pixels width height)
