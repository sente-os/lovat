module Sounds = Map.Make (String)

type device = {
  device : Sound.t;
  mutable loaded : Sound.sound option Sounds.t;
  files : Files.t;
  mutable voices : Play.Voice.t;
  mutable speaks : (string * Sound.sound) option;  (** the last who did *)
  mutable music : Sound.sound option;
  mutable told : Sound.sound option;  (** what is read aloud *)
}

type t = device option

let complain message = prerr_endline ("commandos: no sound: " ^ message)

let open_ files ~volume =
  match Sound.open_ () with
  | Ok device ->
      Sound.volume device volume;
      Some
        {
          device;
          loaded = Sounds.empty;
          files;
          voices = Play.Voice.start;
          speaks = None;
          music = None;
          told = None;
        }
  | Error error ->
      complain (Sound.error_to_string error);
      None

let close = Option.iter (fun t -> Sound.close t.device)
let path name = Printf.sprintf "DATOS/RECURSOS/SONIDO/WAVE/%s.WAV" name

(* Each is read the first time it is heard. *)
let at_path t path =
  match Sounds.find_opt path t.loaded with
  | Some sound -> sound
  | None ->
      let sound =
        match Files.read t.files path with
        | Error message ->
            complain message;
            None
        | Ok bytes -> (
            match Sound.load t.device bytes with
            | Ok sound -> Some sound
            | Error error ->
                complain (Sound.error_to_string error);
                None)
      in
      t.loaded <- Sounds.add path sound t.loaded;
      sound

let sound t name = at_path t (path name)
let voice name = "ESA/" ^ name

let say_one t (man, (line : Play.Voice.line)) =
  let silent =
    match t.speaks with
    | Some (who, sound) when Sound.sounds t.device sound -> (
        match line with
        | Dies when String.equal who man ->
            Sound.stop t.device sound;
            true
        | Dies | Chosen | Goes | Does | Refuses | Hurt -> false)
    | Some _ | None -> true
  in
  if silent then (
    let has name = Option.is_some (Files.find t.files (path (voice name))) in
    let voices, said = Play.Voice.next t.voices ~has man line in
    t.voices <- voices;
    Option.iter
      (fun sound ->
        t.speaks <- Some (man, sound);
        Sound.play t.device sound ~left:1. ~right:1.)
      (Option.bind said (fun name -> sound t (voice name))))

let say t lines = Option.iter (fun t -> List.iter (say_one t) lines) t

(* A guess: full within the view, and gone two views away. *)
let play t cues ~x ~y ~width =
  let wide = float_of_int width in
  let one t (cue : Play.World.cue) =
    let at_x, at_y = Formats.Place.on_map cue.at in
    let aside = float_of_int (at_x - x) /. wide in
    let far = Float.hypot aside (float_of_int (at_y - y) /. wide) in
    let loud = Float.max 0. (Float.min 1. (1.5 -. (0.75 *. far))) in
    if loud > 0. then
      let turn = Float.max (-1.) (Float.min 1. aside) *. 0.6 in
      Option.iter
        (Sound.play t.device
           ~left:(loud *. Float.min 1. (1. -. turn))
           ~right:(loud *. Float.min 1. (1. +. turn)))
        (sound t cue.sound)
  in
  Option.iter (fun device -> List.iter (one device) cues) t

(* Over the whole map. It begins again where it ends, fainter each time. *)
let siren t loud =
  Option.iter
    (fun device ->
      match (loud, sound device "SIRENA") with
      | Some loud, Some sound when not (Sound.sounds device.device sound) ->
          Sound.play device.device sound ~left:loud ~right:loud
      | None, Some sound when Sound.sounds device.device sound ->
          Sound.stop device.device sound
      | (Some _ | None), (Some _ | None) -> ())
    t

let volume t part = Option.iter (fun t -> Sound.volume t.device part) t

(* One after another, so that the old one is gone before the new begins. *)
let replaced t old path =
  Option.iter (Sound.stop t.device) old;
  let sound = Option.bind path (at_path t) in
  Option.iter (Sound.play t.device ~left:1. ~right:1.) sound;
  sound

let music t path = Option.iter (fun t -> t.music <- replaced t t.music path) t
let tell t path = Option.iter (fun t -> t.told <- replaced t t.told path) t

let tell_bytes t bytes =
  let begin_ t bytes =
    match Sound.load t.device bytes with
    | Ok sound ->
        Sound.play t.device sound ~left:1. ~right:1.;
        t.told <- Some sound
    | Error error -> complain (Sound.error_to_string error)
  in
  tell t None;
  Option.iter (fun t -> Option.iter (begin_ t) bytes) t

let telling t =
  match t with
  | Some { device; told = Some sound; _ } -> Sound.sounds device sound
  | Some { told = None; _ } | None -> false

let musical t =
  match t with
  | Some { device; music = Some sound; _ } -> Sound.sounds device sound
  | Some { music = None; _ } | None -> false
