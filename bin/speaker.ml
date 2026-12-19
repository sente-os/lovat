module Sounds = Map.Make (String)

type device = {
  device : Sound.t;
  mutable loaded : Sound.sound option Sounds.t;
  archive : Formats.Archive.t;
  mutable voices : Play.Voice.t;
  mutable speaks : (string * Sound.sound) option;  (** the last who did *)
}

type t = device option

let complain message = prerr_endline ("commandos: no sound: " ^ message)

let open_ archive =
  match Sound.open_ () with
  | Ok device ->
      Some
        {
          device;
          loaded = Sounds.empty;
          archive;
          voices = Play.Voice.start;
          speaks = None;
        }
  | Error error ->
      complain (Sound.error_to_string error);
      None

let close = Option.iter (fun t -> Sound.close t.device)
let path name = Printf.sprintf "DATOS/RECURSOS/SONIDO/WAVE/%s.WAV" name

(* Each is read the first time it is heard. *)
let sound t name =
  match Sounds.find_opt name t.loaded with
  | Some sound -> sound
  | None ->
      let path = path name in
      let sound =
        match Formats.Archive.find t.archive path with
        | None ->
            complain ("the game's archive has no " ^ path);
            None
        | Some bytes -> (
            match Sound.load t.device bytes with
            | Ok sound -> Some sound
            | Error error ->
                complain (Sound.error_to_string error);
                None)
      in
      t.loaded <- Sounds.add name sound t.loaded;
      sound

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
    let has name =
      Option.is_some (Formats.Archive.find t.archive (path (voice name)))
    in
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
