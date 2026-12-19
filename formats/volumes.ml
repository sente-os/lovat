type tile = {
  x : int;
  y : int;
  width : int;
  height : int;
  from_x : int;
  from_y : int;
  picture : string;
  mirrored : bool;
  flipped : bool;
  light : bool;
}

type volume = {
  name : string;
  y : int;
  bottom : int;
  height : int;
  tiles : tile list;
}

type t = { width : int; height : int; volumes : volume list }
type error = Bad_line of { line : int; text : string } | No_size

let error_to_string = function
  | Bad_line { line; text } ->
      Printf.sprintf "line %d of the map is not understood: %s" line text
  | No_size -> "the map does not say its size"

let ( let* ) = Result.bind

let unquoted field =
  match String.split_on_char '"' field with
  | [ _; inside; _ ] -> inside
  | _ -> String.trim field

(* A line is a word, its fields between commas, and a comment after ';'. No
   name in the original's maps holds a comma or a semicolon. *)
let words line =
  let code =
    match String.index_opt line ';' with
    | Some stop -> String.sub line 0 stop
    | None -> line
  in
  let code = String.trim (String.map (function '\t' -> ' ' | c -> c) code) in
  match String.index_opt code ' ' with
  | None -> (code, [])
  | Some stop ->
      let fields = String.sub code stop (String.length code - stop) in
      ( String.sub code 0 stop,
        List.map unquoted (String.split_on_char ',' fields) )

let tile fields =
  match fields with
  | [ x; y; width; height; from_x; from_y; _unused; picture; how ]
    when String.length how = 3 -> (
      match
        List.map int_of_string_opt [ x; y; width; height; from_x; from_y ]
      with
      | [ Some x; Some y; Some width; Some height; Some from_x; Some from_y ] ->
          Some
            {
              x;
              y;
              width;
              height;
              from_x;
              from_y;
              picture = String.uppercase_ascii picture;
              mirrored = how.[0] = 'X';
              flipped = how.[1] = 'Y';
              light = how.[2] = 'L';
            }
      | _ -> None)
  | _ -> None

let volume ~name ~y ~bottom ~height =
  match List.map int_of_string_opt [ y; bottom; height ] with
  | [ Some y; Some bottom; Some height ] ->
      Some { name; y; bottom; height; tiles = [] }
  | _ -> None

type reading = { size : (int * int) option; read : volume list }
(** [read] and each volume's tiles are last first. *)

let line_into reading line =
  match (words line, reading.read) with
  | ("MAPDIMXY", [ width; height ]), _ -> (
      match (int_of_string_opt width, int_of_string_opt height) with
      | Some width, Some height when width > 0 && height > 0 ->
          Some { reading with size = Some (width, height) }
      | _ -> None)
  | (("POLY" | "POLYRAMPA"), name :: _x :: y :: bottom :: height :: _), read
  | ("POLYZOOM", name :: _x :: y :: bottom :: _ :: height :: _), read ->
      Option.map
        (fun volume -> { reading with read = volume :: read })
        (volume ~name ~y ~bottom ~height)
  | ("TILE", fields), volume :: before ->
      Option.map
        (fun tile ->
          let volume = { volume with tiles = tile :: volume.tiles } in
          { reading with read = volume :: before })
        (tile fields)
  | (("TILE" | "MAPDIMXY" | "POLY" | "POLYRAMPA" | "POLYZOOM"), _), _ -> None
  (* The volumes' shapes, which a picture does not need, and the braces. *)
  | _ -> Some reading

let of_string s =
  let rec lines reading number = function
    | [] -> Ok reading
    | text :: rest -> (
        match line_into reading text with
        | Some reading -> lines reading (number + 1) rest
        | None -> Error (Bad_line { line = number; text = String.trim text }))
  in
  let* reading =
    lines { size = None; read = [] } 1 (String.split_on_char '\n' s)
  in
  match reading.size with
  | None -> Error No_size
  | Some (width, height) ->
      let volumes =
        List.rev_map
          (fun volume -> { volume with tiles = List.rev volume.tiles })
          reading.read
      in
      Ok { width; height; volumes }
