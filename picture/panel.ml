module Sprite = Formats.Sprite

type button = { face : Sprite.t; outline : Sprite.t option }

type pictures = {
  bar : Sprite.t * Sprite.t;
  strap : Sprite.t * Sprite.t;
  frame : Sprite.t;
  blood : Sprite.t;
  lie_down : button;
  stand_up : button;
  help : button;
  camera : button;
  eye : button;
  knapsack : Sprite.t;
  corner : button;
}

type face = { portrait : Sprite.t; health : float; flashes : bool }
type item = { button : button; x : int; y : int }
type side = Left | Right

type notebook = {
  page : Sprite.t;
  shown : float;
  dots : (int * int * int) list;
  drawn : (Sprite.t * int * int) list;
  seen : (int * int * int * int) option;
}

type part =
  | Face of int
  | Item of int
  | Lie_down
  | Stand_up
  | Help
  | Camera
  | Eye
  | Corner
  | Page of int * int
  | Bare

type t = {
  pictures : pictures;
  width : int;
  height : int;
  side : side;
  notebook : notebook option;
  knapsack : bool;
  faces : (int * face) list;  (** by their left sides *)
  buttons : (int * int * button * part) list;
      (** by their top left corners, a later one over an earlier *)
}

let bar_height = 45
let strap_width = 36

(* Its picture is clear along its inner edge but for the buckles, and the map is
   seen there. *)
let webbing_width = 30
let first_face = 5
let between_faces = 65

(* Where the frame's picture leaves room for the face, and for the tube. *)
let portrait_at = 3
let tube_left = 47
let tube_bottom = 39
let notebook_top = 47
let corner_left = 6

let room ~width ~height ~side =
  ( (match side with Left -> webbing_width | Right -> 0),
    bar_height,
    Int.max 1 (width - webbing_width),
    Int.max 1 (height - bar_height) )

let knapsack_at t =
  ( (match t.side with
    | Left -> 0
    | Right -> t.width - Sprite.width t.pictures.knapsack),
    t.height - Sprite.height t.pictures.knapsack )

(* In the original the first button follows the bar's first picture, which is
   as long as six faces on the screens of 640 and 800, but not on that of 1024;
   this is never over a face. *)
let standing pictures ~width ~faces =
  let eye = width - Sprite.width pictures.eye.face in
  let lie_down =
    Int.max
      (Sprite.width (fst pictures.bar) + 15)
      (first_face + (faces * between_faces) + 5)
  in
  [
    (lie_down, 14, pictures.lie_down, Lie_down);
    (lie_down + 50, 0, pictures.stand_up, Stand_up);
    (eye - 100, 5, pictures.help, Help);
    (eye - 70, 0, pictures.camera, Camera);
    (eye, 0, pictures.eye, Eye);
  ]

let make pictures ~width ~height ~side ?notebook ?items faces =
  let t =
    {
      pictures;
      width;
      height;
      side;
      notebook;
      knapsack = Option.is_some items;
      faces = List.mapi (fun n f -> (first_face + (n * between_faces), f)) faces;
      buttons = standing pictures ~width ~faces:(List.length faces);
    }
  in
  let left, top = knapsack_at t in
  let place n { button; x; y } =
    let x =
      match side with
      | Right -> x
      | Left -> Sprite.width pictures.knapsack - x - Sprite.width button.face
    in
    (left + x, top + y, button, Item n)
  in
  let items = List.mapi place (Option.value items ~default:[]) in
  { t with buttons = t.buttons @ items }

let notebook_left t { page; shown; _ } =
  let out =
    Float.to_int (Float.round (shown *. float_of_int (Sprite.width page)))
  in
  match t.side with Left -> out - Sprite.width page | Right -> t.width - out

let corner_top { page; _ } picture =
  let up = if Sprite.width page > Sprite.height page then 2 else 1 in
  Sprite.height page - up - Sprite.height picture

(* As near as this to a button's picture is on it: some are thin. *)
let near = 3

let on_picture sprite ~x ~y =
  let shows x y =
    x >= 0 && y >= 0
    && x < Sprite.width sprite
    && y < Sprite.height sprite
    &&
    match Sprite.pixel sprite ~x ~y with
    | Clear -> false
    | Half _ | Whole _ -> true
  in
  let around = List.init ((2 * near) + 1) (fun n -> n - near) in
  List.exists
    (fun dy -> List.exists (fun dx -> shows (x + dx) (y + dy)) around)
    around

let within sprite ~left ~top ~x ~y =
  left <= x
  && x < left + Sprite.width sprite
  && top <= y
  && y < top + Sprite.height sprite

let on_notebook t ~x ~y =
  Option.bind t.notebook (fun notebook ->
      let left = notebook_left t notebook in
      if not (within notebook.page ~left ~top:notebook_top ~x ~y) then None
      else
        let x = x - left and y = y - notebook_top in
        let corner = t.pictures.corner.face in
        let top = corner_top notebook corner in
        if within corner ~left:corner_left ~top ~x ~y then Some Corner
        else Some (Page (x, y)))

let on_webbing t ~x ~y =
  y < bar_height
  ||
  match t.side with
  | Left -> x < webbing_width
  | Right -> x >= t.width - webbing_width

let at t ~x ~y =
  let on_button (left, top, button, part) =
    if on_picture button.face ~x:(x - left) ~y:(y - top) then Some part
    else None
  in
  let on_knapsack () =
    let left, top = knapsack_at t in
    if t.knapsack && on_picture t.pictures.knapsack ~x:(x - left) ~y:(y - top)
    then Some Bare
    else None
  in
  let on_face () =
    let holds (left, _) = within t.pictures.frame ~left ~top:0 ~x ~y in
    Option.map (fun n -> Face n) (List.find_index holds t.faces)
  in
  let on_the_rest () = if on_webbing t ~x ~y then Some Bare else None in
  let otherwise next found =
    match found with Some _ -> found | None -> next ()
  in
  List.find_map on_button (List.rev t.buttons)
  |> otherwise on_knapsack
  |> otherwise (fun () -> on_notebook t ~x ~y)
  |> otherwise on_face |> otherwise on_the_rest

(* The first picture once, and the second as often as it takes. *)
let along (first, second) ~until ~length draw =
  draw first 0;
  let rec on at =
    if at < until then (
      draw second at;
      on (at + length second))
  in
  on (length first)

let draw_webbing t canvas =
  let strap_left =
    match t.side with Left -> 0 | Right -> t.width - strap_width
  in
  let mirrored = match t.side with Left -> true | Right -> false in
  along t.pictures.strap ~until:(t.height - bar_height) ~length:Sprite.height
    (fun sprite down ->
      Canvas.lay_sprite canvas ~mirrored ~x:strap_left ~y:(bar_height + down)
        sprite);
  along t.pictures.bar ~until:t.width ~length:Sprite.width (fun sprite x ->
      Canvas.lay_sprite canvas ~x ~y:0 sprite)

(* RGB565, all of its red. *)
let flash_colour = 0xf800

let draw_face t canvas (left, { portrait; health; flashes }) =
  Canvas.lay_sprite canvas ~x:left ~y:0 t.pictures.frame;
  Canvas.lay_sprite canvas ~x:(left + portrait_at) ~y:portrait_at portrait;
  (if flashes then
     let right = portrait_at + Sprite.width portrait - 1
     and bottom = portrait_at + Sprite.height portrait - 1 in
     List.iter
       (fun inset ->
         Canvas.box canvas
           ~left:(left + portrait_at + inset)
           ~top:(portrait_at + inset)
           ~right:(left + right - inset)
           ~bottom:(bottom - inset) flash_colour)
       [ 0; 1 ]);
  let full = Sprite.height t.pictures.blood in
  let part = Float.max 0. (Float.min 1. health) in
  let lost = full - Float.to_int (Float.ceil (part *. float_of_int full)) in
  Canvas.lay_sprite canvas t.pictures.blood ~from:lost ~x:(left + tube_left)
    ~y:(tube_bottom - full)

(* RGB565, all of its green. *)
let seen_colour = 0x07e0

let draw_notebook t canvas notebook =
  let left = notebook_left t notebook in
  let on_page ~x ~y sprite =
    Canvas.lay_sprite canvas ~x:(left + x) ~y:(notebook_top + y) sprite
  in
  on_page ~x:0 ~y:0 notebook.page;
  List.iter (fun (sprite, x, y) -> on_page ~x ~y sprite) notebook.drawn;
  let on_it (x, y, _) =
    x >= 0 && y >= 0
    && x < Sprite.width notebook.page
    && y < Sprite.height notebook.page
  in
  let dot (x, y, colour) =
    let set dx dy =
      Canvas.set canvas ~x:(left + x + dx) ~y:(notebook_top + y + dy) colour
    in
    List.iter
      (fun (dx, dy) -> set dx dy)
      [ (0, 0); (-1, 0); (1, 0); (0, -1); (0, 1) ]
  in
  List.iter dot (List.filter on_it notebook.dots);
  Option.iter
    (fun (its_left, top, right, bottom) ->
      Canvas.box canvas seen_colour ~left:(left + its_left)
        ~right:(left + right) ~top:(notebook_top + top)
        ~bottom:(notebook_top + bottom))
    notebook.seen;
  let corner = t.pictures.corner.face in
  on_page ~x:corner_left ~y:(corner_top notebook corner) corner

(* Those that have a line round them. A place on the page has none. *)
let same a b =
  match (a, b) with
  | Item a, Item b | Face a, Face b -> Int.equal a b
  | Lie_down, Lie_down
  | Stand_up, Stand_up
  | Help, Help
  | Camera, Camera
  | Eye, Eye
  | Corner, Corner ->
      true
  | ( ( Face _ | Item _ | Lie_down | Stand_up | Help | Camera | Eye | Corner
      | Page _ | Bare ),
      _ ) ->
      false

let draw t ?(over = Bare) canvas =
  draw_webbing t canvas;
  List.iter (draw_face t canvas) t.faces;
  Option.iter (draw_notebook t canvas) t.notebook;
  (match (t.notebook, t.pictures.corner.outline) with
  | Some notebook, Some outline when same over Corner ->
      Canvas.lay_sprite canvas outline
        ~x:(notebook_left t notebook + corner_left)
        ~y:(notebook_top + corner_top notebook t.pictures.corner.face)
  | (Some _ | None), _ -> ());
  (if t.knapsack then
     let x, y = knapsack_at t in
     let mirrored = match t.side with Left -> true | Right -> false in
     Canvas.lay_sprite canvas ~mirrored ~x ~y t.pictures.knapsack);
  List.iter
    (fun (x, y, button, part) ->
      Canvas.lay_sprite canvas ~x ~y button.face;
      if same over part then
        Option.iter (Canvas.lay_sprite canvas ~x ~y) button.outline)
    t.buttons
