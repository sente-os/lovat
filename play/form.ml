type value = Word of string | List of value list
type 'a t = { write : 'a -> value; read : value -> 'a option }

let ( let* ) = Option.bind

(* {1 As text} *)

let plain = function
  | '(' | ')' | '%' | ' ' | '\n' | '\r' | '\t' -> false
  | _ -> true

(* What would end a word is written by its number; an empty one is a lone
   sign. *)
let escaped word =
  if String.equal word "" then "%"
  else if String.for_all plain word then word
  else
    String.concat ""
      (List.map
         (fun letter ->
           if plain letter then String.make 1 letter
           else Printf.sprintf "%%%02x" (Char.code letter))
         (List.of_seq (String.to_seq word)))

let unescaped word =
  let rec read = function
    | [] -> Some []
    | '%' :: a :: b :: rest ->
        let* code = int_of_string_opt (Printf.sprintf "0x%c%c" a b) in
        let* rest = read rest in
        Some (Char.chr (code land 255) :: rest)
    | '%' :: _ -> None
    | letter :: rest ->
        let* rest = read rest in
        Some (letter :: rest)
  in
  if String.equal word "%" then Some ""
  else if not (String.contains word '%') then Some word
  else
    Option.map
      (fun letters -> String.of_seq (List.to_seq letters))
      (read (List.of_seq (String.to_seq word)))

let to_string value =
  let text = Buffer.create 65536 in
  let rec add = function
    | Word word -> Buffer.add_string text (escaped word)
    | List values ->
        Buffer.add_char text '(';
        List.iteri
          (fun n value ->
            if n > 0 then Buffer.add_char text ' ';
            add value)
          values;
        Buffer.add_char text ')'
  in
  add value;
  Buffer.contents text

type token = Opens | Closes | Is of string

let tokens text =
  let until = String.length text in
  let rec word_end at =
    if at < until && (plain text.[at] || Char.equal text.[at] '%') then
      word_end (at + 1)
    else at
  in
  let rec read at found =
    if at >= until then List.rev found
    else
      match text.[at] with
      | '(' -> read (at + 1) (Opens :: found)
      | ')' -> read (at + 1) (Closes :: found)
      | ' ' | '\n' | '\r' | '\t' -> read (at + 1) found
      | _ ->
          let next = word_end at in
          read next (Is (String.sub text at (next - at)) :: found)
  in
  read 0 []

(* [around] are the lists that are open, the innermost first, each with what it
   has so far, the last first. *)
let of_string text =
  let rec read around tokens =
    match (tokens, around) with
    | [], [ [ value ] ] -> Some value
    | [], _ -> None
    | Opens :: rest, _ -> read ([] :: around) rest
    | Closes :: rest, inner :: outer :: further ->
        read ((List (List.rev inner) :: outer) :: further) rest
    | Closes :: _, ([] | [ _ ]) -> None
    | Is word :: rest, inner :: further ->
        let* word = unescaped word in
        read ((Word word :: inner) :: further) rest
    | Is _ :: _, [] -> None
  in
  read [ [] ] (tokens text)

(* {1 Simple things} *)

let map of_ to_ form =
  {
    write = (fun whole -> form.write (to_ whole));
    read = (fun value -> Option.map of_ (form.read value));
  }

let one_word to_ of_ =
  {
    write = (fun it -> Word (to_ it));
    read = (function Word word -> of_ word | List _ -> None);
  }

let word = one_word Fun.id Option.some
let int = one_word string_of_int int_of_string_opt
let bool = one_word string_of_bool bool_of_string_opt
let float = one_word (Printf.sprintf "%h") float_of_string_opt

let option form =
  {
    write = (function None -> List [] | Some it -> List [ form.write it ]);
    read =
      (function
      | List [] -> Some None
      | List [ value ] -> Option.map Option.some (form.read value)
      | List (_ :: _ :: _) | Word _ -> None);
  }

(* Some of these are long, as a prisoner's every footprint. *)
let all read values =
  let rec go found = function
    | [] -> Some (List.rev found)
    | value :: rest ->
        let* it = read value in
        go (it :: found) rest
  in
  go [] values

let list form =
  {
    write = (fun them -> List (List.map form.write them));
    read = (function List values -> all form.read values | Word _ -> None);
  }

let pair a b =
  {
    write = (fun (x, y) -> List [ a.write x; b.write y ]);
    read =
      (function
      | List [ x; y ] ->
          let* x = a.read x in
          let* y = b.read y in
          Some (x, y)
      | List _ | Word _ -> None);
  }

let triple a b c =
  {
    write = (fun (x, y, z) -> List [ a.write x; b.write y; c.write z ]);
    read =
      (function
      | List [ x; y; z ] ->
          let* x = a.read x in
          let* y = b.read y in
          let* z = c.read z in
          Some (x, y, z)
      | List _ | Word _ -> None);
  }

let place =
  map
    (fun (x, y, z) -> { Formats.Place.x; y; z })
    (fun { Formats.Place.x; y; z } -> (x, y, z))
    (triple float float float)

(* {1 By its parts} *)

type 'whole part = {
  name : string;
  written : 'whole -> value;
  put : value -> 'whole -> 'whole option;
}

let part name form get set =
  {
    name;
    written = (fun whole -> form.write (get whole));
    put =
      (fun value whole -> Option.map (fun it -> set it whole) (form.read value));
  }

let rec same a b =
  match (a, b) with
  | Word a, Word b -> String.equal a b
  | List a, List b -> List.equal same a b
  | Word _, List _ | List _, Word _ -> false

let changes parts ~from whole =
  List
    (List.filter_map
       (fun part ->
         let now = part.written whole in
         if same now (part.written from) then None
         else Some (List [ Word part.name; now ]))
       parts)

let changed parts ~from = function
  | Word _ -> None
  | List values ->
      List.fold_left
        (fun whole value ->
          let* whole = whole in
          match value with
          | List [ Word name; value ] -> (
              match
                List.find_opt (fun part -> String.equal part.name name) parts
              with
              | Some part -> part.put value whole
              | None -> Some whole)
          | List _ | Word _ -> None)
        (Some from) values

let whole parts ~usual =
  { write = changes parts ~from:usual; read = changed parts ~from:usual }
