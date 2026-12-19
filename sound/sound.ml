type t = unit
type sound = int
type error = Sdl of string

let error_to_string (Sdl message) = message

external raw_open : unit -> (unit, string) result = "commandos_sound_open"
external raw_close : unit -> unit = "commandos_sound_close"
external raw_load : string -> (int, string) result = "commandos_sound_load"
external raw_play : int -> float -> float -> unit = "commandos_sound_play"
external raw_sounds : int -> bool = "commandos_sound_sounds"
external raw_stop : int -> unit = "commandos_sound_stop"
external raw_volume : float -> unit = "commandos_sound_volume"
external raw_playing : unit -> int = "commandos_sound_playing"

let sdl result = Result.map_error (fun message -> Sdl message) result
let open_ () = sdl (raw_open ())
let close () = raw_close ()
let load () bytes = sdl (raw_load bytes)
let within part = Float.max 0. (Float.min 1. part)
let play () sound ~left ~right = raw_play sound (within left) (within right)
let sounds () sound = raw_sounds sound
let stop () sound = raw_stop sound
let volume () part = raw_volume (within part)
let playing () = raw_playing ()
