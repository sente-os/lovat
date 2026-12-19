module Bitmap = Formats.Bitmap
module Canvas = Picture.Canvas
module Colour = Formats.Colour
module Font = Formats.Font
module Mission = Play.Mission
module Panel = Picture.Panel
module Pictures = Map.Make (String)
module Sprite = Formats.Sprite
module Texts = Formats.Texts
module Wad = Formats.Wad

type man = {
  name : string;
  health : float;
  alive : bool;
  led : bool;
  flashes : bool;  (** his face has a red edge now *)
  turned : float;
  things : string list;
  counts : (string * int) list;
}

type hand = Tool of string | Looking | Filming | Asking

type notebook = {
  shown : float;
  ours : (int * int) list;
  theirs : (int * int) list;
  goals : (int * int) list;
  seen : int * int * int * int;
}

type thing = { normal : Panel.button; pressed : Panel.button; x : int; y : int }
type page = { picture : Sprite.t; of_map : Mission.notebook }

type t = {
  sizes : (int * Panel.pictures) list;  (** by the width of the screen *)
  eye_pressed : Sprite.t;
  camera_sign : Sprite.t option;
  goal : Sprite.t option;
  portraits : Sprite.t array Pictures.t;
  things : thing Pictures.t;
  photographs : thing Pictures.t;  (** by the men's names *)
  pointers : Wad.t;
  page : page option;
  notes : Canvas.t option;
  help : Canvas.t option array;
  words : Texts.t;
  tips : Formats.Tips.tip list;
  font : Font.t option;
}

let ( let* ) = Result.bind
let folder = "DATOS/RECURSOS/BMPS/SYSTEM/"
let complain message = prerr_endline ("commandos: " ^ message)

(* What the game can be played without. *)
let optional = function
  | Ok found -> Some found
  | Error message ->
      complain message;
      None

type files = {
  wad : string;
  face : string;
  outline : string;
  palette : string option;  (** its colours while it is pressed *)
  at : int * int;
  called : string;  (** the key of its name *)
}

let files wad face outline ?palette at called =
  Some { wad; face; outline; palette; at; called }

let files_of = function
  | "IT_ACTIVADOR" ->
      files "ACTIVADO" "DETONADO.RLE" "M_DETONA.RLE" ~palette:"P_DETONA.PAL"
        (-8, 79) "ABOM"
  | "IT_ALICATE" ->
      files "ALICATE" "ALICATE.RLE" "M_ALICAT.RLE" ~palette:"P_ALICAT.PAL"
        (67, 11) "ALIC"
  | "IT_BOMBATIEMPO" ->
      files "CARTUCHO" "CARTUCH.RLE" "M_CARTUC.RLE" ~palette:"P_CARTUC.PAL"
        (8, 118) "TBOM"
  | "IT_CARTUCHO" ->
      files "CARTUCH2" "CARTUCH2.RLE" "M_CARTU2.RLE" ~palette:"P-CARTU2.PAL"
        (71, 45) "BOMB"
  | "IT_CEPO" ->
      files "CEPO" "CEPO.RLE" "M_CEPO.RLE" ~palette:"P_CEPO.PAL" (-8, -13)
        "CEPO"
  | "IT_GRANADA" ->
      files "GRANADA" "GRANADA.RLE" "M_GRANAD.RLE" ~palette:"P_GRANAD.PAL"
        (20, 45) "GRAN"
  | "IT_INSIGNIA" ->
      files "INSIGNIA" "INSIGNIA.RLE" "M_INSIGN.RLE" ~palette:"P_INSIGN.PAL"
        (8, 52) "INSI"
  | "IT_JERINGUILLALETAL" ->
      files "JERIN" "JERINGA.RLE" "M_JERING.RLE" ~palette:"P_JERING.PAL"
        (68, 56) "JELE"
  | "IT_MIRILLA" ->
      files "MIRILLA" "MIRATELE.RLE" "M_MIRATE.RLE" ~palette:"P_MIRATE.PAL"
        (0, 12) "MIRA"
  | "IT_PIOLET" ->
      files "PIOLET" "PIOLET1.RLE" "M_PIOLE1.RLE" ~palette:"P_PIOLE1.PAL"
        (-8, 27) "PIOL"
  | "IT_UNIFORME" ->
      files "UNIFORME" "UNIFORME.RLE" "M_UNIFOR.RLE" ~palette:"P_UNIFOR.PAL"
        (-23, 52) "UNIF"
  | "IT_ACTSENUELOOFF" ->
      files "SENUELO" "INTERRUP.RLE" "M_INTERR.RLE" (8, 79) "ASOF"
  | "IT_ACTSENUELOON" ->
      files "SENUELO" "P_IN0000.RLE" "M_INTERR.RLE" (8, 79) "ASON"
  | "IT_ARPON" ->
      files "ARPON" "ARPON.RLE" "M_ARPON.RLE" ~palette:"P_ARPON.PAL" (16, 6)
        "ARPO"
  | "IT_BALSA" ->
      files "BALSA" "BOTE.RLE" "M_BOTE.RLE" ~palette:"P_BOTE.PAL" (-23, 52)
        "BALS"
  | "IT_BOTIQUIN" ->
      files "BOTIQUIN" "BOTIQUIN.RLE" "M_BOTIQU.RLE" ~palette:"P_BOTIQU.PAL"
        (42, -12) "BOTI"
  | "IT_CAMUFLARSE" ->
      files "CAMUFLAR" "PALA.RLE" "M_PALA.RLE" ~palette:"P_PALA.PAL" (60, 90)
        "CAMU"
  | "IT_CUCHILLO" ->
      files "CUCHILLO" "MACHETE.RLE" "M_MACHET.RLE" ~palette:"P_MACHET.PAL"
        (-7, 7) "CUCH"
  | "IT_MANO" ->
      files "MANO" "MANO.RLE" "M_MANO.RLE" ~palette:"P_MANO.PAL" (50, -66)
        "MANO"
  | "IT_METRALLETA" ->
      files "METRALLE" "METRALLE.RLE" "M_METRAL.RLE" ~palette:"P_METRAL.PAL"
        (-12, -2) "METR"
  | "IT_PISTOLA" ->
      files "PISTOLA" "PISTOLA.RLE" "M_PISTOL.RLE" ~palette:"P_PISTOL.PAL"
        (59, 46) "PIST"
  | "IT_SEGNUELO" ->
      files "SENUELO" "SENUEL.RLE" "M_SENUEL.RLE" ~palette:"P_SENUEL.PAL"
        (-9, 48) "SEGN"
  | "IT_TRAJEBUZO" ->
      files "TRAJEBU" "BOMBONA.RLE" "M_BOMBON.RLE" ~palette:"P_BOMBON.PAL"
        (57, 85) "TRBU"
  | _ -> None

(* {1 Reading them} *)

let picture wads ~wad name =
  let* pictures = wads (folder ^ wad ^ ".WAD") in
  Option.to_result
    ~none:(Printf.sprintf "%s has no picture %s" wad name)
    (Wad.find pictures name)

let button wads name outline =
  let* face = picture wads ~wad:"GLOBAL/GLOBAL" name in
  Ok
    {
      Panel.face;
      outline = Result.to_option (picture wads ~wad:"GLOBAL/GLOBAL" outline);
    }

(* The original has the bar and the strap for each size of its screen. *)
let sizes = [ (1024, 768); (800, 600); (640, 480) ]

let of_size wads (width, height) =
  let global = picture wads ~wad:"GLOBAL/GLOBAL" in
  let of_size =
    picture wads ~wad:(Printf.sprintf "GLOBAL/%dX%d" width height)
  in
  let* first = of_size "BARRA01.BMP" in
  let* second = of_size "BARRA02.BMP" in
  let* down = of_size "BARS0000.RLE" in
  let further = Result.value (of_size "BARS0001.RLE") ~default:down in
  let* frame = global "MARC0000.RLE" in
  let* blood = global "SANGRE.BMP" in
  let* lie_down = button wads "AGACHAR.RLE" "M_AGACHA.RLE" in
  let* stand_up = button wads "DEPIE.RLE" "M_DEPIE.RLE" in
  let* help = button wads "INTERROG.RLE" "M_INTER.RLE" in
  let* camera = button wads "CAMARA.RLE" "M_CAMARA.RLE" in
  let* eye = button wads "P_OJOAL0.BMP" "M_OJOALE.RLE" in
  let* knapsack = global "MOCHILA.RLE" in
  let* corner = button wads "DOBLEZ.RLE" "M_DOBLEZ.RLE" in
  Ok
    ( width,
      {
        Panel.bar = (first, second);
        strap = (down, further);
        frame;
        blood;
        lie_down;
        stand_up;
        help;
        camera;
        eye;
        knapsack;
        corner;
      } )

(* Every one, or the first that cannot be had. *)
let rec all f = function
  | [] -> Ok []
  | one :: rest ->
      let* one = f one in
      let* rest = all f rest in
      Ok (one :: rest)

(* A face turns, grey and then in colour, over the first eight of ten pictures;
   the last is a skull. *)
let turns = 10

let portraits_of wads man =
  let wad = "CARAS/" ^ man in
  let* pictures = wads (folder ^ wad ^ ".WAD") in
  let names = Wad.names pictures in
  let one n =
    let* name =
      let suffix = Printf.sprintf "%04d.BMP" n in
      Option.to_result
        ~none:(Printf.sprintf "%s has no face %d" wad n)
        (List.find_opt (String.ends_with ~suffix) names)
    in
    picture wads ~wad name
  in
  Result.map Array.of_list (all one (List.init turns (fun n -> n + 1)))

let thing wads { wad; face; outline; palette; at = x, y; called = _ } =
  let wad = "OPCIONES/" ^ wad in
  let* pictures = wads (folder ^ wad ^ ".WAD") in
  let* normal = picture wads ~wad face in
  let outline = Result.to_option (picture wads ~wad outline) in
  let pressed =
    Option.value ~default:normal
      (Option.bind palette (fun palette -> Wad.find_as pictures face ~palette))
  in
  Ok
    {
      normal = { face = normal; outline };
      pressed = { face = pressed; outline };
      x;
      y;
    }

let photograph = "IT_CARA"

(* Each man's has a number of his own in its name, as [FOTO06.RLE]. *)
let photograph_of wads man =
  let wad = "CARAS/" ^ man in
  let* pictures = wads (folder ^ wad ^ ".WAD") in
  let* name =
    Option.to_result
      ~none:(wad ^ " has no photograph")
      (List.find_opt
         (fun name ->
           String.length name = String.length "FOTO06.RLE"
           && String.starts_with ~prefix:"FOTO" name)
         (Wad.names pictures))
  in
  let* normal = picture wads ~wad name in
  let outline =
    Result.to_option (picture wads ~wad:"CARAS/COMUN" "M_FOTO.RLE")
  in
  let palette = "P_" ^ Filename.remove_extension name ^ ".PAL" in
  let pressed =
    Option.value ~default:normal (Wad.find_as pictures name ~palette)
  in
  Ok
    {
      normal = { face = normal; outline };
      pressed = { face = pressed; outline };
      x = 4;
      y = -120;
    }

let bitmap file name =
  let* bytes = file name in
  Result.map_error
    (fun error -> name ^ ": " ^ Bitmap.error_to_string error)
    (Bitmap.of_string bytes)

let canvas_of sprite =
  let canvas =
    Canvas.create ~width:(Sprite.width sprite) ~height:(Sprite.height sprite)
  in
  Canvas.lay_sprite canvas ~x:0 ~y:0 sprite;
  canvas

(* {1 The notes} *)

let paper = { Colour.red = 205; green = 210; blue = 163 }
let label_ink = { Colour.red = 255; green = 0; blue = 0 }
let ink = { Colour.red = 0; green = 0; blue = 0 }
let notes_left = 90
let notes_lines = 25

(* The last line of the notes' words holds this alone. *)
let end_of_notes = "%k"

let notes file ~font ~words ~briefing =
  let* page = bitmap file (folder ^ "MISC/MBRIEFMA.BMP") in
  let* own = file ("DATOS/MISIONES/" ^ briefing) in
  let own = Texts.of_string own in
  let canvas = canvas_of page in
  let write = Picture.Letters.draw canvas font ~paper in
  let heading (key, y) =
    Option.iter (write ~x:notes_left ~y ~ink:label_ink) (Texts.find words key);
    Option.iter (write ~x:(notes_left + 60) ~y ~ink) (Texts.find own key)
  in
  List.iter heading [ ("DATE", 110); ("PLAC", 125); ("TITL", 140) ];
  let rec line n =
    if n < notes_lines then
      match Texts.find own (Printf.sprintf "%04d" n) with
      | Some text when not (String.starts_with ~prefix:end_of_notes text) ->
          write ~x:notes_left ~y:(180 + (12 * n)) ~ink text;
          line (n + 1)
      | Some _ | None -> ()
  in
  line 0;
  (* Ours: the original says it nowhere on the page. *)
  write ~x:notes_left ~y:415 ~ink:label_ink
    "Click: begin      F1: help, with every key      Ctrl+B: these notes";
  Ok canvas

let load ~file (mission : Mission.t) =
  let wads path =
    let* bytes = file path in
    Result.map_error
      (fun error -> path ^ ": " ^ Wad.error_to_string error)
      (Wad.of_string bytes)
  in
  let* sizes = all (of_size wads) sizes in
  let* eye_pressed = picture wads ~wad:"GLOBAL/GLOBAL" "P_OJOAL1.BMP" in
  let camera_sign = optional (picture wads ~wad:"GLOBAL/GLOBAL" "CAMAESQU.RLE")
  and goal = optional (picture wads ~wad:"GLOBAL/GLOBAL" "CIRC0006.RLE") in
  let* portraits =
    all
      (fun (man, _) ->
        Result.map (fun faces -> (man, faces)) (portraits_of wads man))
      mission.knapsacks
  in
  let photographs =
    List.filter_map
      (fun (man, _) ->
        Option.map
          (fun picture -> (man, picture))
          (optional (photograph_of wads man)))
      mission.knapsacks
  in
  let kinds =
    List.sort_uniq String.compare
      (List.concat_map
         (fun (_, items) ->
           List.map (fun (item : Mission.item) -> item.kind) items)
         mission.knapsacks)
  in
  let known kind =
    match files_of kind with
    | Some files -> Some (kind, files)
    | None ->
        complain ("not known yet: the item " ^ kind);
        None
  in
  let* things =
    all
      (fun (kind, files) ->
        Result.map (fun thing -> (kind, thing)) (thing wads files))
      (List.filter_map known kinds)
  in
  let* pointers = wads (folder ^ "GLOBAL/CURSORES.WAD") in
  let words =
    Option.fold ~none:(Texts.of_string "") ~some:Texts.of_string
      (optional (file "DATOS/MISIONES/GLOBAL.STR"))
  in
  let font =
    optional
      (let* bytes = file "DATOS/FONTS/COMANDO.FNT" in
       Result.map_error Font.error_to_string (Font.of_string bytes))
  in
  let page =
    Option.bind mission.notebook (fun (of_map : Mission.notebook) ->
        Option.map
          (fun picture -> { picture; of_map })
          (optional (bitmap file (folder ^ "LIBRETAS/" ^ of_map.picture))))
  in
  let notes =
    match (font, mission.briefing) with
    | Some font, Some briefing -> optional (notes file ~font ~words ~briefing)
    | Some _, None | None, (Some _ | None) -> None
  in
  let help =
    Array.init 9 (fun n ->
        let name = if n = 0 then "HELPMENU" else Printf.sprintf "HELP%02d" n in
        Option.map canvas_of
          (optional (bitmap file (folder ^ "MISC/" ^ name ^ ".BMP"))))
  in
  let tips =
    match mission.tips with
    | None -> []
    | Some name ->
        Option.fold ~none:[] ~some:Formats.Tips.of_string
          (optional (file ("DATOS/MISIONES/" ^ name)))
  in
  Ok
    {
      sizes;
      eye_pressed;
      camera_sign;
      goal;
      portraits = Pictures.of_list portraits;
      things = Pictures.of_list things;
      photographs = Pictures.of_list photographs;
      pointers;
      page;
      notes;
      help;
      words;
      tips;
      font;
    }

(* {1 The panel} *)

(* The photograph is of whoever is led, as the first of several. *)
let thing_of t ~leds kind =
  if String.equal kind photograph then
    match leds with
    | (man : man) :: _ -> Pictures.find_opt man.name t.photographs
    | [] -> None
  else Pictures.find_opt kind t.things

(* In the order of their knapsacks. *)
let items t (mission : Mission.t) ~men =
  match List.filter (fun man -> man.led) men with
  | [] -> []
  | leds ->
      let has kind (man : man) = List.exists (String.equal kind) man.things in
      let kinds =
        List.concat_map
          (fun (_, items) ->
            List.map (fun (item : Mission.item) -> item.kind) items)
          mission.knapsacks
      in
      let once kinds kind =
        if List.exists (String.equal kind) kinds then kinds
        else kinds @ [ kind ]
      in
      let kinds = List.fold_left once [] kinds @ [ photograph ] in
      List.filter
        (fun kind ->
          Option.is_some (thing_of t ~leds kind) && List.for_all (has kind) leds)
        kinds

let portrait faces man =
  if man.alive then
    let looks = 7 in
    faces.(Float.to_int (Float.round (man.turned *. float_of_int looks)))
  else faces.(turns - 1)

let on_page { of_map; _ } (x, y) =
  ( Float.to_int (of_map.x +. (float_of_int x *. of_map.scale)),
    Float.to_int (of_map.y +. (float_of_int y *. of_map.scale)) )

let on_map t (x, y) =
  match t.page with
  | Some { of_map; _ } when of_map.scale > 0. ->
      ( Float.to_int ((float_of_int x -. of_map.x) /. of_map.scale),
        Float.to_int ((float_of_int y -. of_map.y) /. of_map.scale) )
  | Some _ | None -> (0, 0)

let page_size t =
  Option.map
    (fun { picture; _ } -> (Sprite.width picture, Sprite.height picture))
    t.page

(* Where the pencilled circle's middle is in its picture. *)
let goal_x = 22
let goal_y = 73
let ours_colour = Colour.on_screen { red = 0; green = 0; blue = 255 }
let theirs_colour = Colour.on_screen { red = 255; green = 0; blue = 0 }

let notebook t { shown; ours; theirs; goals; seen = left, top, width, height } =
  Option.map
    (fun page ->
      let dot colour at =
        let x, y = on_page page at in
        (x, y, colour)
      in
      let within low high n = Int.max low (Int.min high n) in
      let seen =
        let left, top = on_page page (left, top)
        and right, bottom = on_page page (left + width, top + height) in
        let across = within 0 (Sprite.width page.picture - 1)
        and down = within 0 (Sprite.height page.picture - 1) in
        (across left, down top, across right, down bottom)
      in
      {
        Panel.page = page.picture;
        shown;
        dots =
          List.map (dot theirs_colour) theirs @ List.map (dot ours_colour) ours;
        drawn =
          (match t.goal with
          | None -> []
          | Some circle ->
              List.map
                (fun at ->
                  let x, y = on_page page at in
                  (circle, x - goal_x, y - goal_y))
                goals);
        seen = Some seen;
      })
    t.page

(* The largest that the screen is not too small for. *)
let pictures_for t ~width =
  let rec first = function
    | [ (_, last) ] -> Some last
    | (wide, pictures) :: rest ->
        if wide <= width then Some pictures else first rest
    | [] -> None
  in
  first t.sizes

let panel t (mission : Mission.t) ~men ~hand ~notebook:seen ~width ~height ~side
    =
  match pictures_for t ~width with
  | None -> invalid_arg "Desk.panel: loaded without its pictures"
  | Some pictures ->
      let face (name, _) =
        let man = List.find_opt (fun (m : man) -> String.equal m.name name) men
        and faces = Pictures.find_opt name t.portraits in
        match (faces, man) with
        | Some faces, Some man ->
            Some
              {
                Panel.portrait = portrait faces man;
                health = man.health;
                flashes = man.flashes;
              }
        | Some faces, None ->
            Some
              {
                Panel.portrait = faces.(turns - 1);
                health = 0.;
                flashes = false;
              }
        | None, (Some _ | None) -> None
      in
      let in_hand kind =
        match hand with
        | Some (Tool tool) -> String.equal tool kind
        | Some (Looking | Filming | Asking) | None -> false
      in
      let leds = List.filter (fun man -> man.led) men in
      let item kind =
        Option.map
          (fun { normal; pressed; x; y } ->
            { Panel.button = (if in_hand kind then pressed else normal); x; y })
          (thing_of t ~leds kind)
      in

      let pictures =
        match hand with
        | Some Looking ->
            { pictures with eye = { pictures.eye with face = t.eye_pressed } }
        | Some (Tool _ | Filming | Asking) | None -> pictures
      in
      let items =
        if List.exists (fun man -> man.led) men then
          Some (List.filter_map item (items t mission ~men))
        else None
      in
      Panel.make pictures ~width ~height ~side ?notebook:(notebook t seen)
        ?items
        (List.filter_map face mission.knapsacks)

let pointer t name = Wad.find t.pointers name
let following t = t.camera_sign
let notes t = t.notes
let help t n = if n >= 0 && n < Array.length t.help then t.help.(n) else None

(* {1 Words} *)

let text t key = Texts.find t.words key

let place_name t ~x ~y =
  Option.bind
    (List.find_opt
       (fun (tip : Formats.Tips.tip) ->
         tip.x <= x
         && x < tip.x + tip.width
         && tip.y <= y
         && y < tip.y + tip.height)
       t.tips)
    (fun tip -> text t tip.key)

(* Some go on to say how many are left, as [%d]. *)
let item_name t kind ~count =
  Option.bind (files_of kind) (fun { called; _ } ->
      Option.map
        (fun name ->
          match (String.index_opt name '%', count) with
          | Some at, Some count when at + 1 < String.length name ->
              let from = at + 2 in
              Printf.sprintf "%s%d%s" (String.sub name 0 at) count
                (String.sub name from (String.length name - from))
          | Some _, _ ->
              Option.fold
                (String.index_opt name ':')
                ~none:name ~some:(String.sub name 0)
          | None, _ -> name)
        (text t called))

let tip_paper = { Colour.red = 41; green = 41; blue = 24 }
let tip_ink = { Colour.red = 229; green = 233; blue = 150 }

let tell t canvas ~left ~right (x, y) words =
  Option.iter
    (fun font ->
      let wide = Picture.Letters.width font words + 8 and high = 18 in
      let x = Int.max left (Int.min x (right - wide)) in
      let y = Int.max 0 (Int.min y (Canvas.height canvas - high)) in
      for row = y to y + high - 1 do
        for column = x to x + wide - 1 do
          Canvas.set canvas ~x:column ~y:row (Colour.on_screen tip_paper)
        done
      done;
      Canvas.box canvas ~left:x ~top:y
        ~right:(x + wide - 1)
        ~bottom:(y + high - 1)
        (Colour.on_screen tip_ink);
      Picture.Letters.draw canvas font ~x:(x + 4) ~y:(y + 1) ~ink:tip_ink
        ~paper:tip_paper words)
    t.font
