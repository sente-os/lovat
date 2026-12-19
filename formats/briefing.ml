type place = Of of string | At of int * int
type pace = { most : float; gains : float }

type act =
  | Film of string
  | Film_over
  | Fade_out
  | Picture of string
  | Fade_over
  | Music of string
  | Tell of { wave : string; words : string option }
  | Told_over
  | Map_shown of bool
  | Look_at of place
  | Go_to of place * pace
  | Go_over
  | Scale of float
  | Scale_to of float * pace
  | Scale_over
  | Break

type step = { wait : int; act : act; stay : int }

let words text =
  List.filter
    (fun word -> not (String.equal word ""))
    (String.split_on_char ' '
       (String.map (function '\t' | '\r' -> ' ' | c -> c) text))

(* What is after the first [mark], to the line's end. *)
let after mark line =
  Option.map
    (fun at -> String.sub line (at + 1) (String.length line - at - 1))
    (String.index_opt line mark)

let before mark line =
  match String.index_opt line mark with
  | Some at -> String.sub line 0 at
  | None -> line

let first text = match words text with [] -> None | word :: _ -> Some word

let place text =
  let text = String.trim (before '$' text) in
  match String.index_opt text '[' with
  | Some _ -> (
      match
        Option.map (fun inner -> words (before ']' inner)) (after '[' text)
      with
      | Some (x :: y :: _) -> (
          match (int_of_string_opt x, int_of_string_opt y) with
          | Some x, Some y -> Some (At (x, y))
          | Some _, None | None, _ -> None)
      | Some ([] | [ _ ]) | None -> None)
  | None -> (
      match words text with
      | "B" :: name :: _ -> Some (Of (String.uppercase_ascii name))
      | _ -> None)

(* Slow, middling, usual and quick. *)
let pace text ~usual ~slow ~slower ~quick =
  let letters = words (before '$' text) in
  let has letter = List.exists (String.equal letter) letters in
  if has "M" then slower
  else if has "L" then slow
  else if has "R" then quick
  else usual

let going text =
  pace text
    ~usual:{ most = 50.; gains = 3.5 }
    ~slow:{ most = 25.; gains = 1.75 }
    ~slower:{ most = 10.; gains = 0.7 }
    ~quick:{ most = 90.; gains = 6.3 }

let scaling text =
  pace text
    ~usual:{ most = 0.03; gains = 0.015 }
    ~slow:{ most = 0.015; gains = 0.0075 }
    ~slower:{ most = 0.0075; gains = 0.00325 }
    ~quick:{ most = 0.06; gains = 0.03 }

let scale text = Option.bind (first (before '$' text)) float_of_string_opt

let act name ~given ~told =
  let file make = Option.map make (first (before '$' given)) in
  match name with
  | "STARTVIDEO" -> file (fun name -> Film name)
  | "WAITVIDEO" -> Some Film_over
  | "STARTFADEOUT" -> Some Fade_out
  | "STARTBLENDFADE" -> file (fun name -> Picture name)
  | "WAITFADE" -> Some Fade_over
  | "STARTWAVEM" -> file (fun name -> Music name)
  | "STARTWAVE" -> file (fun wave -> Tell { wave; words = told })
  | "WAITWAVE" -> Some Told_over
  | "VIDEO" ->
      Some
        (Map_shown (not (String.starts_with ~prefix:"0" (String.trim given))))
  | "SETPOS" -> Option.map (fun place -> Look_at place) (place given)
  | "STARTGOTO" ->
      Option.map (fun place -> Go_to (place, going given)) (place given)
  | "WAITGOTO" -> Some Go_over
  | "SETZOOM" -> Option.map (fun scale -> Scale scale) (scale given)
  | "STARTZOOM" ->
      Option.map (fun scale -> Scale_to (scale, scaling given)) (scale given)
  | "WAITZOOM" -> Some Scale_over
  | "BREAK" -> Some Break
  | _ -> None

let step line =
  let told = Option.map String.trim (after '%' line) in
  let line = before '%' line in
  match words (before '#' line) with
  | wait :: name :: _ ->
      let given = Option.value (after '#' line) ~default:"" in
      let stay =
        Option.value
          (Option.bind (after '$' line) (fun text ->
               Option.bind (first text) int_of_string_opt))
          ~default:0
      in
      Option.bind (int_of_string_opt wait) (fun wait ->
          Option.map (fun act -> { wait; act; stay }) (act name ~given ~told))
  | [] | [ _ ] -> None

let of_string text = List.filter_map step (String.split_on_char '\n' text)
