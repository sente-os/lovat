module Sprite = Formats.Sprite

type face = { portrait : Sprite.t; health : float; led : bool }
type item = { button : Sprite.t; outline : Sprite.t option; chosen : bool }
type placed = { left : int; top : int; width : int; height : int }

type t = {
  frame : Sprite.t;
  blood : Sprite.t;
  faces : (placed * face) list;
  items : (placed * item) list;
}

type part = Face of int | Item of int

let gap = 6

(* Where the frame's picture leaves room for the face, and for the tube. *)
let portrait_at = 3
let tube_left = 47
let tube_top = 4

(* Down from the top, and on in another column where the next has no room. The
   columns go left from [right], each as wide as its widest. *)
let rec columns ~right ~height items =
  let rec fill top taken = function
    | item :: rest
      when List.is_empty taken || top + Sprite.height item.button <= height ->
        fill (top + Sprite.height item.button + gap) ((top, item) :: taken) rest
    | rest -> (List.rev taken, rest)
  in
  match fill gap [] items with
  | [], _ -> []
  | column, rest ->
      let wide =
        List.fold_left
          (fun wide (_, item) -> Int.max wide (Sprite.width item.button))
          0 column
      in
      let place (top, item) =
        let width = Sprite.width item.button in
        ( {
            left = right - wide + ((wide - width) / 2);
            top;
            width;
            height = Sprite.height item.button;
          },
          item )
      in
      List.map place column @ columns ~right:(right - wide - gap) ~height rest

let make ~frame ~blood ~width ~height faces items =
  let place n face =
    ( {
        left = gap + (n * (Sprite.width frame + gap));
        top = gap;
        width = Sprite.width frame;
        height = Sprite.height frame;
      },
      face )
  in
  {
    frame;
    blood;
    faces = List.mapi place faces;
    items = columns ~right:(width - gap) ~height items;
  }

(* Its rows from [from] down. *)
let lay ?(from = 0) canvas sprite ~left ~top =
  for y = from to Sprite.height sprite - 1 do
    for x = 0 to Sprite.width sprite - 1 do
      Canvas.lay canvas ~x:(left + x) ~y:(top + y) (Sprite.pixel sprite ~x ~y)
    done
  done

(* RGB565, all of its green. *)
let led_colour = 0x07e0

let border canvas { left; top; width; height } =
  for x = left - 1 to left + width do
    Canvas.set canvas ~x ~y:(top - 1) led_colour;
    Canvas.set canvas ~x ~y:(top + height) led_colour
  done;
  for y = top - 1 to top + height do
    Canvas.set canvas ~x:(left - 1) ~y led_colour;
    Canvas.set canvas ~x:(left + width) ~y led_colour
  done

let draw t canvas =
  let draw_face (({ left; top; _ } as placed), { portrait; health; led }) =
    lay canvas t.frame ~left ~top;
    lay canvas portrait ~left:(left + portrait_at) ~top:(top + portrait_at);
    let full = Sprite.height t.blood in
    let part = Float.max 0. (Float.min 1. health) in
    let lost = full - Float.to_int (Float.ceil (part *. float_of_int full)) in
    lay canvas t.blood ~from:lost ~left:(left + tube_left) ~top:(top + tube_top);
    if led then border canvas placed
  in
  let draw_item ({ left; top; _ }, { button; outline; chosen }) =
    lay canvas button ~left ~top;
    if chosen then Option.iter (lay canvas ~left ~top) outline
  in
  List.iter draw_face t.faces;
  List.iter draw_item t.items

let at t ~x ~y =
  let holds ({ left; top; width; height }, _) =
    left <= x && x < left + width && top <= y && y < top + height
  in
  match List.find_index holds t.faces with
  | Some n -> Some (Face n)
  | None -> Option.map (fun n -> Item n) (List.find_index holds t.items)
