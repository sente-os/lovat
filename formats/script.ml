type t = Word of string | List of t list
type error = Unopened of { line : int } | Unclosed

let error_to_string = function
  | Unopened { line } ->
      Printf.sprintf "line %d ends a list that never began" line
  | Unclosed -> "the script ends within a list"

let spaced line =
  let b = Buffer.create (String.length line + 16) in
  String.iter
    (function
      | ('[' | ']') as bracket -> Printf.bprintf b " %c " bracket
      | '\t' | '\r' -> Buffer.add_char b ' '
      | c -> Buffer.add_char b c)
    line;
  Buffer.contents b

let tokens line =
  if String.starts_with ~prefix:"#" (String.trim line) then []
  else
    List.filter
      (fun token -> not (String.equal token ""))
      (String.split_on_char ' ' (spaced line))

let of_string s =
  (* [outer] holds the lists not yet ended, the innermost first, and each
     list's items are last first. *)
  let rec read ~outer items number = function
    | [] -> (
        match outer with [] -> Ok (List.rev items) | _ :: _ -> Error Unclosed)
    | line :: rest -> in_line ~outer items number rest (tokens line)
  and in_line ~outer items number rest = function
    | [] -> read ~outer items (number + 1) rest
    | "[" :: tokens -> in_line ~outer:(items :: outer) [] number rest tokens
    | "]" :: tokens -> (
        match outer with
        | [] -> Error (Unopened { line = number })
        | before :: outer ->
            in_line ~outer (List (List.rev items) :: before) number rest tokens)
    | token :: tokens -> in_line ~outer (Word token :: items) number rest tokens
  in
  read ~outer:[] [] 1 (String.split_on_char '\n' s)

let field items name =
  let wanted = "." ^ String.lowercase_ascii name in
  (* A name with nothing after it is followed by the next name. *)
  let is_name word =
    String.length word > 1
    && word.[0] = '.'
    && not (word.[1] >= '0' && word.[1] <= '9')
  in
  let rec find = function
    | Word word :: rest when String.equal (String.lowercase_ascii word) wanted
      -> (
        match rest with
        | [] -> None
        | Word next :: _ when is_name next -> None
        | item :: _ -> Some item)
    | _ :: rest -> find rest
    | [] -> None
  in
  find items

let rec anywhere items name =
  match field items name with
  | Some item -> Some item
  | None ->
      List.find_map
        (function Word _ -> None | List items -> anywhere items name)
        items

let word items name =
  match field items name with
  | Some (Word word) -> Some word
  | Some (List _) | None -> None

let list items name =
  match field items name with
  | Some (List items) -> Some items
  | Some (Word _) | None -> None

let number items name = Option.bind (word items name) float_of_string_opt

let place items name =
  match list items name with
  | Some [ Word x; Word y; Word z ] -> (
      match List.map float_of_string_opt [ x; y; z ] with
      | [ Some x; Some y; Some z ] -> Some { Place.x; y; z }
      | _ -> None)
  | Some _ | None -> None
