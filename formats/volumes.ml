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
  hidden : bool;
}

type outline = Round of int | Corners of (int * int) list

type volume = {
  name : string;
  x : int;
  y : int;
  bottom : int;
  height : int;
  outline : outline;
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
              hidden = String.starts_with ~prefix:"-" picture;
            }
      | _ -> None)
  | _ -> None

let volume ~name ~x ~y ~bottom ~height =
  match List.map int_of_string_opt [ x; y; bottom; height ] with
  | [ Some x; Some y; Some bottom; Some height ] ->
      Some { name; x; y; bottom; height; outline = Corners []; tiles = [] }
  | _ -> None

type reading = { size : (int * int) option; read : volume list }
(** [read] and each volume's tiles and corners are last first. *)

let line_into reading line =
  match (words line, reading.read) with
  | ("MAPDIMXY", [ width; height ]), _ -> (
      match (int_of_string_opt width, int_of_string_opt height) with
      | Some width, Some height when width > 0 && height > 0 ->
          Some { reading with size = Some (width, height) }
      | _ -> None)
  | (("POLY" | "POLYRAMPA"), name :: x :: y :: bottom :: height :: _), read
  | ("POLYZOOM", name :: x :: y :: bottom :: _ :: height :: _), read ->
      Option.map
        (fun volume -> { reading with read = volume :: read })
        (volume ~name ~x ~y ~bottom ~height)
  | ("TILE", fields), volume :: before ->
      Option.map
        (fun tile ->
          let volume = { volume with tiles = tile :: volume.tiles } in
          { reading with read = volume :: before })
        (tile fields)
  | ("RADIO", [ radius ]), volume :: before ->
      Option.map
        (fun radius ->
          {
            reading with
            read = { volume with outline = Round radius } :: before;
          })
        (int_of_string_opt radius)
  | ("POINT", [ x; y ]), ({ outline = Corners corners; _ } as volume) :: before
    -> (
      match (int_of_string_opt x, int_of_string_opt y) with
      | Some x, Some y ->
          let outline = Corners ((x, y) :: corners) in
          Some { reading with read = { volume with outline } :: before }
      | _ -> None)
  | ( ( ( "RADIO" | "POINT" | "TILE" | "MAPDIMXY" | "POLY" | "POLYRAMPA"
        | "POLYZOOM" ),
        _ ),
      _ ) ->
      None
  (* The braces, and what nothing here needs yet. *)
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
          (fun volume ->
            let outline =
              match volume.outline with
              | Round radius -> Round radius
              | Corners corners -> Corners (List.rev corners)
            in
            { volume with outline; tiles = List.rev volume.tiles })
          reading.read
      in
      Ok { width; height; volumes }

type one_tile = { x : int; y : int; mirrored : bool }

type swap = {
  volume : string;
  pictures : (string * string option) list;
  only : one_tile option;
}

let swap t swaps =
  let same a b =
    String.equal (String.uppercase_ascii a) (String.uppercase_ascii b)
  in
  let shown swap (tile : tile) =
    let old =
      List.find_opt (fun (old, _) -> same old tile.picture) swap.pictures
    in
    match (swap.only, old) with
    | None, Some (_, None) -> None
    | None, Some (_, Some picture) -> Some { tile with picture; hidden = false }
    | None, None -> Some { tile with hidden = false }
    | Some { x; y; mirrored }, Some (_, picture) when tile.x = x && tile.y = y
      ->
        Option.map
          (fun picture -> { tile with picture; mirrored; hidden = false })
          picture
    | Some _, (Some _ | None) -> Some tile
  in
  let change (volume : volume) =
    List.fold_left
      (fun (volume : volume) swap ->
        if same swap.volume volume.name then
          { volume with tiles = List.filter_map (shown swap) volume.tiles }
        else volume)
      volume swaps
  in
  { t with volumes = List.map change t.volumes }

let lower t names ~by =
  let sinks (volume : volume) =
    List.exists
      (fun name ->
        String.equal
          (String.uppercase_ascii name)
          (String.uppercase_ascii volume.name))
      names
  in
  let is_water volume = volume.bottom < 0 && volume.height < 10 in
  let water =
    List.fold_left
      (fun highest volume ->
        if is_water volume then Int.max highest volume.bottom else highest)
      Int.min_int t.volumes
  in
  let change volume =
    if by <= 0 || not (sinks volume) then volume
    else if is_water volume then
      let longer (tile : tile) = { tile with height = tile.height + by } in
      { volume with tiles = List.map longer volume.tiles }
    else
      let down (tile : tile) = { tile with y = tile.y + by } in
      (* Over the water, and behind the quay it lies at. *)
      { volume with bottom = water + 1; tiles = List.map down volume.tiles }
  in
  { t with volumes = List.map change t.volumes }

(* How far up and down the ground the volume reaches at [x], or at its side
   nearest to [x]. *)
let reach (volume : volume) x =
  let x = x -. float_of_int volume.x and middle = float_of_int volume.y in
  match volume.outline with
  | Corners [] -> (middle, middle)
  | Round radius ->
      let radius = float_of_int radius in
      let across = Float.min (Float.abs x) radius in
      let half = sqrt ((radius *. radius) -. (across *. across)) in
      (middle -. half, middle +. half)
  | Corners (first :: _ as corners) ->
      let real (x, y) = (float_of_int x, float_of_int y) in
      let corners = List.map real corners in
      let xs = List.map fst corners in
      let x =
        Float.max
          (List.fold_left Float.min Float.infinity xs)
          (Float.min (List.fold_left Float.max Float.neg_infinity xs) x)
      in
      let rec sides low high = function
        | (x0, y0) :: ((x1, y1) :: _ as rest) ->
            let low, high =
              if x < Float.min x0 x1 || x > Float.max x0 x1 then (low, high)
              else if Float.equal x0 x1 then
                ( Float.min low (Float.min y0 y1),
                  Float.max high (Float.max y0 y1) )
              else
                let y = y0 +. ((y1 -. y0) *. (x -. x0) /. (x1 -. x0)) in
                (Float.min low y, Float.max high y)
            in
            sides low high rest
        | [ _ ] | [] -> (middle +. low, middle +. high)
      in
      sides Float.infinity Float.neg_infinity (corners @ [ real first ])

let hides (volume : volume) (place : Place.t) =
  let top = float_of_int (volume.bottom + volume.height) in
  let far, near = reach volume place.x in
  volume.bottom >= 0 && volume.height > 0 && place.z < top
  && (place.y < (far +. near) /. 2.
     || (place.y <= near && place.z < float_of_int volume.bottom))
