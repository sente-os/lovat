module Sprite = Formats.Sprite
module Letters = Stdlib.Map.Make (Char)

type t = { letters : Sprite.t Letters.t; height : int }

(* What the files call each letter that is not its own name. Some sets have one
   of two names for the same. *)
let names = function
  | ('0' .. '9' | '@') as letter -> [ "0000000" ^ String.make 1 letter ]
  | 'A' .. 'Z' as letter -> [ String.make 1 letter ]
  | ':' -> [ "2PUNTOS0" ]
  | '!' -> [ "ADMIRA01" ]
  | '&' -> [ "AND00000" ]
  | '\'' -> [ "APOSTROF" ]
  | '*' -> [ "ASTERISC" ]
  | '\\' -> [ "BARRA001" ]
  | '/' -> [ "BARRA007" ]
  | ',' -> [ "COMA0000"; "COMA" ]
  | '[' -> [ "CORCHT01" ]
  | ']' -> [ "CORCHT02" ]
  | '$' -> [ "DOLAR000" ]
  | '_' -> [ "GUIOBAJO" ]
  | '-' -> [ "GUION000" ]
  | '?' -> [ "INTEROG2" ]
  | '\xbf' -> [ "INTEROG1" ]
  | '\xa1' -> [ "ADMIRA02" ]
  | '+' -> [ "MAS00000" ]
  | '(' -> [ "PARENT01" ]
  | ')' -> [ "PARENT02" ]
  | '%' -> [ "PORCENTG" ]
  | ';' -> [ "PUNTCOMA" ]
  | '.' -> [ "PUNTO000" ]
  | '\xd1' -> [ "EGNE" ]
  | '\xc7' -> [ "CEDILLA" ]
  | '\xdf' -> [ "BETA" ]
  | '\xc6' -> [ "AE" ]
  | '\xc0' .. '\xc5' as letter ->
      [ Printf.sprintf "A%d" (Char.code letter - 0xbf) ]
  | '\xc8' .. '\xca' as letter ->
      [ Printf.sprintf "E%d" (Char.code letter - 0xc7) ]
  | '\xcb' -> [ "E5" ]
  | '\xcc' .. '\xce' as letter ->
      [ Printf.sprintf "I%d" (Char.code letter - 0xcb) ]
  | '\xcf' -> [ "I5" ]
  | '\xd2' .. '\xd6' as letter ->
      [ Printf.sprintf "O%d" (Char.code letter - 0xd1) ]
  | '\xd9' .. '\xdb' as letter ->
      [ Printf.sprintf "U%d" (Char.code letter - 0xd8) ]
  | '\xdc' -> [ "U5" ]
  | '\xdd' -> [ "Y1" ]
  | _ -> []

let make wad =
  let letters =
    List.fold_left
      (fun letters letter ->
        match
          List.find_map
            (fun name -> Formats.Wad.find wad (name ^ ".RLE"))
            (names letter)
        with
        | Some sprite -> Letters.add letter sprite letters
        | None -> letters)
      Letters.empty (List.init 256 Char.chr)
  in
  let height =
    Letters.fold
      (fun _ sprite height -> Int.max height (Sprite.height sprite))
      letters 0
  in
  { letters; height }

let height t = t.height

(* The sets have capital letters alone. *)
let letter t letter =
  let capital =
    match letter with
    | '\xe0' .. '\xf6' | '\xf8' .. '\xfd' -> Char.chr (Char.code letter - 32)
    | letter -> Char.uppercase_ascii letter
  in
  Letters.find_opt capital t.letters

let between = 2
let space t = t.height / 4

let step t c =
  match letter t c with
  | Some sprite -> Sprite.width sprite + between
  | None -> space t

let width t words = String.fold_left (fun wide c -> wide + step t c) 0 words

let draw canvas t ~x ~y words =
  let last =
    String.fold_left
      (fun x c ->
        Option.iter
          (fun sprite -> Canvas.lay_sprite canvas ~x ~y sprite)
          (letter t c);
        x + step t c)
      x words
  in
  ignore (last : int)

let draw_middle canvas t ~x ~y words =
  draw canvas t ~x:(x - (width t words / 2)) ~y words
