type surface = Bare | Shallow | Snow | Deep

type sector = {
  corners : int array;
  slope : float * float * float;
  surface : surface;
  walkable : bool;
  blind : bool;
  climbed : bool;
}

type t = {
  points : (float * float) array;
  sectors : sector array;
  first_above : int;
  zones : (string * int list) list;
  climbed_between : (int * int) list;
}

type error = Ends_early | Not_a_number of string | Bad_sector of int

let error_to_string = function
  | Ends_early -> "the mission's ground ends too early"
  | Not_a_number word -> "the mission's ground has no number at " ^ word
  | Bad_sector n ->
      Printf.sprintf "sector %d of the mission's ground is not understood" n

let ( let* ) = Result.bind

(* Each reader takes the words left, and gives what it read and the rest. *)
let name = function
  | [] -> Error Ends_early
  | name :: rest -> Ok (String.uppercase_ascii name, rest)

let word read = function
  | [] -> Error Ends_early
  | word :: rest -> (
      match read word with
      | Some value -> Ok (value, rest)
      | None -> Error (Not_a_number word))

let whole = word int_of_string_opt
let real = word float_of_string_opt

let many count read words =
  let rec more n read_already words =
    if n >= count then Ok (List.rev read_already, words)
    else
      let* value, words = read n words in
      more (n + 1) (value :: read_already) words
  in
  more 0 [] words

let point _ words =
  let* x, words = real words in
  let* y, words = real words in
  Ok ((x, y), words)

let surface = function
  | 0 -> Some Bare
  | 1 -> Some Shallow
  | 2 -> Some Snow
  | 3 -> Some Deep
  | _ -> None

(* docs/rules.md lists them all: 4 is for good, and 8 for now, as at a door. *)
let walkable flags = flags land (4 lor 8) = 0
let blind flags = flags land 16 <> 0

(* The original does nothing with the two numbers before the flags. *)
let sector ~points n words =
  let* count, words = whole words in
  let* a, words = real words in
  let* b, words = real words in
  let* c, words = real words in
  let* kind, words = whole words in
  let* _, words = real words in
  let* _, words = real words in
  let* flags, words = whole words in
  let* corners, words = many count (fun _ -> whole) words in
  let known corner = corner >= 0 && corner < points in
  match surface kind with
  | Some surface when count >= 3 && List.for_all known corners ->
      Ok
        ( {
            corners = Array.of_list corners;
            slope = (a, b, c);
            surface;
            walkable = walkable flags;
            blind = blind flags;
            climbed = flags land 64 <> 0;
          },
          words )
  | Some _ | None -> Error (Bad_sector n)

(* A sector of it is in one of the two lists, and by its place there. *)
let zone ~first_above _ words =
  let* count, words = whole words in
  let* name, words = name words in
  let one _ words =
    let* list, words = whole words in
    let* place, words = whole words in
    Ok ((if list = 0 then place else first_above + place), words)
  in
  let* sectors, words = many count one words in
  Ok ((name, sectors), words)

let pair _ words =
  let* one, words = whole words in
  let* other, words = whole words in
  Ok ((one, other), words)

let of_string s =
  let words =
    List.filter
      (fun word -> not (String.equal word ""))
      (String.split_on_char ' '
         (String.map (function '\n' | '\r' | '\t' -> ' ' | c -> c) s))
  in
  let* count, words = whole words in
  let* points, words = many count point words in
  let sector = sector ~points:(List.length points) in
  let* count, words = whole words in
  let* sectors, words = many count sector words in
  let first_above = List.length sectors in
  let* above, zones, climbed_between =
    if List.is_empty words then Ok ([], [], [])
    else
      let* count, words = whole words in
      let* above, words = many count sector words in
      let* count, words = whole words in
      let* zones, words = many count (zone ~first_above) words in
      let* pairs =
        if List.is_empty words then Ok []
        else
          let* count, words = whole words in
          Result.map fst (many count pair words)
      in
      Ok (above, zones, pairs)
  in
  Ok
    {
      points = Array.of_list points;
      sectors = Array.of_list (sectors @ above);
      first_above;
      zones;
      climbed_between;
    }
