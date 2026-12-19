type t = { name : string; kind : int; corners : (int * int) list }
type error = Bad_line of { line : int; text : string } | Ends_early

let error_to_string = function
  | Bad_line { line; text } -> Printf.sprintf "line %d: %S" line text
  | Ends_early -> "it ends within a part"

let words text =
  List.filter
    (fun word -> not (String.equal word ""))
    (String.split_on_char ' '
       (String.map (function '\t' | '\r' -> ' ' | letter -> letter) text))

let lines text =
  List.filter
    (fun (_, words) -> not (List.is_empty words))
    (List.mapi
       (fun n text -> (n + 1, words text))
       (String.split_on_char '\n' text))

let of_string text =
  let bad (line, words) =
    Error (Bad_line { line; text = String.concat " " words })
  in
  let rec corners count found = function
    | rest when count = 0 -> Ok (List.rev found, rest)
    | [] -> Error Ends_early
    | ((_, words) as line) :: rest -> (
        match List.map int_of_string_opt words with
        | [ Some x; Some y ] -> corners (count - 1) ((x, y) :: found) rest
        | _ -> bad line)
  in
  let rec parts found = function
    | [] -> Ok (List.rev found)
    | ((_, words) as line) :: rest -> (
        match words with
        | count :: name :: kind :: _ -> (
            match (int_of_string_opt count, int_of_string_opt kind) with
            | Some count, Some kind when count > 0 ->
                Result.bind (corners count [] rest) (fun (corners, rest) ->
                    parts ({ name; kind; corners } :: found) rest)
            | _, _ -> bad line)
        | _ -> bad line)
  in
  parts [] (lines text)

(* A line from there to the right crosses its sides an odd number of times. *)
let holds t (x, y) =
  match List.rev t.corners with
  | [] -> false
  | last :: _ ->
      let crosses (x0, y0) (x1, y1) =
        y0 > y <> (y1 > y)
        &&
        let along = float_of_int (y - y0) /. float_of_int (y1 - y0) in
        float_of_int x < float_of_int x0 +. (along *. float_of_int (x1 - x0))
      in
      fst
        (List.fold_left
           (fun (within, from) corner ->
             ((if crosses from corner then not within else within), corner))
           (false, last) t.corners)
