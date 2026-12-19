(* Each view by its edges, left, top, right and bottom, in twelfths. *)
type t = { key : int; way : int; edges : (int * int * int * int) list }

let first = 2
let whole = (0, 0, 12, 12)
let one = { key = first; way = 0; edges = [ whole ] }

(* [count] in a row or a column, between two edges of it. *)
let row count ~top ~bottom =
  List.init count (fun n -> (n * 12 / count, top, (n + 1) * 12 / count, bottom))

let column count ~left ~right =
  List.init count (fun n -> (left, n * 12 / count, right, (n + 1) * 12 / count))

let large_and_column count = (0, 0, 8, 12) :: column count ~left:8 ~right:12
let large_and_row count = (0, 0, 12, 8) :: row count ~top:8 ~bottom:12

(* That the keys mean so many views, and each has several ways, the manual says;
   which ways they are is a guess. *)
let ways key =
  match key - first + 1 with
  | 2 ->
      [
        column 2 ~left:0 ~right:12;
        row 2 ~top:0 ~bottom:12;
        large_and_column 1;
        large_and_row 1;
      ]
  | 3 -> [ large_and_column 2; large_and_row 2; row 3 ~top:0 ~bottom:12 ]
  | 4 ->
      [
        row 2 ~top:0 ~bottom:6 @ row 2 ~top:6 ~bottom:12;
        large_and_column 3;
        large_and_row 3;
      ]
  | 5 ->
      [
        row 2 ~top:0 ~bottom:6 @ row 3 ~top:6 ~bottom:12;
        large_and_column 4;
        large_and_row 4;
      ]
  | 6 ->
      [
        row 3 ~top:0 ~bottom:6 @ row 3 ~top:6 ~bottom:12;
        [ (0, 0, 8, 8); (8, 0, 12, 4); (8, 4, 12, 8) ] @ row 3 ~top:8 ~bottom:12;
      ]
  | _ -> [ [ whole ] ]

let count t = List.length t.edges

let pressed key t =
  let ways = ways key in
  let way = if key = t.key then (t.way + 1) mod List.length ways else 0 in
  match List.nth_opt ways way with
  | Some edges -> { key; way; edges }
  | None -> t

(* So many pixels are left black between two. *)
let between = 2

let rooms t ~left ~top ~width ~height =
  let along length at = length * at / 12 in
  let side from length (a, b) =
    let first = along length a in
    let gap = if b < 12 then between else 0 in
    (from + first, Int.max 1 (along length b - first - gap))
  in
  List.map
    (fun (x0, y0, x1, y1) ->
      let left, width = side left width (x0, x1) in
      let top, height = side top height (y0, y1) in
      (left, top, width, height))
    t.edges
