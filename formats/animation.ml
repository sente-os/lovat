type picture = { name : string; dx : int; dy : int; mirrored : bool }

type sequence = {
  name : string;
  distance : float;
  ticks : float;
  frames : picture array array;
}

type t = sequence list
type error = Bad_line of { line : int; text : string }

let error_to_string (Bad_line { line; text }) =
  Printf.sprintf "line %d of the animation is not understood: %s" line text

let unquoted field =
  match String.split_on_char '"' field with
  | [ _; inside; _ ] -> inside
  | _ -> String.trim field

let words line =
  let line = String.trim line in
  match String.index_opt line ' ' with
  | None -> (line, [])
  | Some stop ->
      let fields = String.sub line stop (String.length line - stop) in
      ( String.sub line 0 stop,
        List.map unquoted (String.split_on_char ',' fields) )

type reading = {
  title : string;
  length : float;
  lasts : float;
  shown : picture list list;
}
(** A sequence being read: its frames, and each one's pictures, last first. *)

let line_into read line =
  match (words line, read) with
  | ( ( ("SEQUENCE" | "NLSEQUENCE" | "CHAINSEQUENCE"),
        title :: _ :: length :: rest ),
      _ ) ->
      let lasts =
        match rest with
        | ticks :: _ -> Option.value (float_of_string_opt ticks) ~default:0.
        | [] -> 0.
      in
      Option.map
        (fun length -> { title; length; lasts; shown = [] } :: read)
        (float_of_string_opt length)
  | ("FRAME", _), sequence :: before ->
      Some ({ sequence with shown = [] :: sequence.shown } :: before)
  | ( ("SPRITE", name :: dx :: dy :: mirrored :: _),
      ({ shown = frame :: shown; _ } as sequence) :: before ) -> (
      match (int_of_string_opt dx, int_of_string_opt dy) with
      | Some dx, Some dy ->
          let mirrored = String.equal mirrored "1" in
          let frame = { name; dx; dy; mirrored } :: frame in
          Some ({ sequence with shown = frame :: shown } :: before)
      | _ -> None)
  | (("SEQUENCE" | "NLSEQUENCE" | "CHAINSEQUENCE" | "FRAME" | "SPRITE"), _), _
    ->
      None
  (* Where a weapon or a load is held, which nothing here shows yet. *)
  | _ -> Some read

let in_order list = Array.of_list (List.rev list)

let of_string s =
  let rec lines read number = function
    | [] ->
        Ok
          (List.rev_map
             (fun { title; length; lasts; shown } ->
               {
                 name = title;
                 distance = length;
                 ticks = lasts;
                 frames = Array.map in_order (in_order shown);
               })
             read)
    | text :: rest -> (
        let text = String.map (function '\t' -> ' ' | c -> c) text in
        match line_into read text with
        | Some read -> lines read (number + 1) rest
        | None -> Error (Bad_line { line = number; text = String.trim text }))
  in
  lines [] 1 (String.split_on_char '\n' s)

let find t name =
  let wanted = String.uppercase_ascii name in
  List.find_opt
    (fun sequence -> String.equal (String.uppercase_ascii sequence.name) wanted)
    t

let first = function [] -> None | sequence :: _ -> Some sequence
let distance sequence = sequence.distance
let ticks sequence = sequence.ticks
let frames sequence = Array.length sequence.frames

let round n ~count =
  let r = n mod count in
  if r < 0 then r + count else r

let picture sequence ~frame ~angle =
  match Array.length sequence.frames with
  | 0 -> None
  | count -> (
      let ways = sequence.frames.(round frame ~count) in
      match Array.length ways with
      | 0 -> None
      | count ->
          let way =
            Float.to_int (Float.round (angle /. 360. *. float_of_int count))
          in
          Some ways.(round way ~count))
