module Mission = Play.Mission
module Panel = Picture.Panel
module Pictures = Map.Make (String)
module Sprite = Formats.Sprite
module Wad = Formats.Wad

type man = { name : string; health : float; led : bool }
type button = { face : Sprite.t; outline : Sprite.t option }

type t = {
  frame : Sprite.t;
  blood : Sprite.t;
  portraits : Sprite.t Pictures.t;
  buttons : button Pictures.t;
  pointers : Wad.t;
}

let ( let* ) = Result.bind
let folder = "DATOS/RECURSOS/BMPS/SYSTEM/"

(* A file, its picture of the thing, and of the line round it. *)
let button_files = function
  | "IT_ACTSENUELOOFF" -> Some ("SENUELO", "INTERRUP.RLE", "M_INTERR.RLE")
  | "IT_ACTSENUELOON" -> Some ("SENUELO", "P_IN0000.RLE", "M_INTERR.RLE")
  | "IT_ARPON" -> Some ("ARPON", "ARPON.RLE", "M_ARPON.RLE")
  | "IT_BALSA" -> Some ("BALSA", "BOTE.RLE", "M_BOTE.RLE")
  | "IT_BOTIQUIN" -> Some ("BOTIQUIN", "BOTIQUIN.RLE", "M_BOTIQU.RLE")
  | "IT_CAMUFLARSE" -> Some ("CAMUFLAR", "PALA.RLE", "M_PALA.RLE")
  | "IT_CUCHILLO" -> Some ("CUCHILLO", "MACHETE.RLE", "M_MACHET.RLE")
  | "IT_MANO" -> Some ("MANO", "MANO.RLE", "M_MANO.RLE")
  | "IT_METRALLETA" -> Some ("METRALLE", "METRALLE.RLE", "M_METRAL.RLE")
  | "IT_PISTOLA" -> Some ("PISTOLA", "PISTOLA.RLE", "M_PISTOL.RLE")
  | "IT_SEGNUELO" -> Some ("SENUELO", "SENUEL.RLE", "M_SENUEL.RLE")
  | "IT_TRAJEBUZO" -> Some ("TRAJEBU", "BOMBONA.RLE", "M_BOMBON.RLE")
  | _ -> None

let picture wad ~file name =
  let* pictures = wad (folder ^ file ^ ".WAD") in
  Option.to_result
    ~none:(Printf.sprintf "%s has no picture %s" file name)
    (Wad.find pictures name)

(* A face turns, grey and then in colour, over nine pictures. This one is in
   colour and looks at the player. *)
let portrait wad man =
  let file = "CARAS/" ^ man in
  let* pictures = wad (folder ^ file ^ ".WAD") in
  let* name =
    Option.to_result
      ~none:(Printf.sprintf "%s has no face" file)
      (List.find_opt (String.ends_with ~suffix:"0007.BMP") (Wad.names pictures))
  in
  picture wad ~file name

let load ~wad (mission : Mission.t) =
  let* frame = picture wad ~file:"GLOBAL/GLOBAL" "MARC0000.RLE" in
  let* blood = picture wad ~file:"GLOBAL/GLOBAL" "SANGRE.BMP" in
  let* portraits =
    List.fold_left
      (fun portraits (man, _) ->
        let* portraits = portraits in
        let* portrait = portrait wad man in
        Ok (Pictures.add man portrait portraits))
      (Ok Pictures.empty) mission.knapsacks
  in
  let kinds =
    List.sort_uniq String.compare
      (List.concat_map
         (fun (_, items) ->
           List.map (fun (item : Mission.item) -> item.kind) items)
         mission.knapsacks)
  in
  let* buttons =
    List.fold_left
      (fun buttons kind ->
        let* buttons = buttons in
        match button_files kind with
        | None ->
            prerr_endline ("commandos: not known yet: the item " ^ kind);
            Ok buttons
        | Some (file, face, outline) ->
            let file = "OPCIONES/" ^ file in
            let* face = picture wad ~file face in
            let outline = Result.to_option (picture wad ~file outline) in
            Ok (Pictures.add kind { face; outline } buttons))
      (Ok Pictures.empty) kinds
  in
  let* pointers = wad (folder ^ "GLOBAL/CURSORES.WAD") in
  Ok { frame; blood; portraits; buttons; pointers }

let in_common = function
  | [] -> []
  | first :: rest ->
      let has (item : Mission.item) =
        List.exists (fun (other : Mission.item) ->
            String.equal item.kind other.kind && other.at_hand)
      in
      List.filter
        (fun (item : Mission.item) ->
          item.at_hand && List.for_all (has item) rest)
        first

let items t (mission : Mission.t) ~men =
  let is_led name =
    List.exists (fun man -> man.led && String.equal man.name name) men
  in
  List.filter
    (fun kind -> Pictures.mem kind t.buttons)
    (List.map
       (fun (item : Mission.item) -> item.kind)
       (in_common
          (List.filter_map
             (fun (name, items) -> if is_led name then Some items else None)
             mission.knapsacks)))

let panel t (mission : Mission.t) ~men ~tool ~width ~height =
  let face (name, _) =
    Option.map
      (fun portrait ->
        match List.find_opt (fun man -> String.equal man.name name) men with
        | Some { health; led; _ } -> { Panel.portrait; health; led }
        | None -> { portrait; health = 0.; led = false })
      (Pictures.find_opt name t.portraits)
  in
  let item kind =
    Option.map
      (fun { face; outline } ->
        let chosen = Option.equal String.equal tool (Some kind) in
        { Panel.button = face; outline; chosen })
      (Pictures.find_opt kind t.buttons)
  in
  Panel.make ~frame:t.frame ~blood:t.blood ~width ~height
    (List.filter_map face mission.knapsacks)
    (List.filter_map item (items t mission ~men))

let pointer t name = Wad.find t.pointers name
