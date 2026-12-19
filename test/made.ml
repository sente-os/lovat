(* The bytes of the original's files, made here: none is the game's own. *)

let u32 n =
  let b = Bytes.create 4 in
  Bytes.set_int32_le b 0 (Int32.of_int n);
  Bytes.to_string b

let field text length = text ^ String.make (length - String.length text) '\000'

let entry ~name ~kind ~size ~start =
  field name 32
  ^ String.make 1 (Char.chr kind)
  ^ "\xcd\xcd\xcd" ^ u32 size ^ u32 start

let last = entry ~name:"DIRECTOR.FIN" ~kind:255 ~size:0 ~start:0

(* DATOS/note.txt, in a folder of its own. *)
let archive contents =
  entry ~name:"datos" ~kind:1 ~size:0 ~start:88
  ^ last
  ^ entry ~name:"note.txt" ~kind:0 ~size:(String.length contents) ~start:176
  ^ last ^ contents

let header ~name ~data ~width ~height =
  field name 32
  ^ u32 (String.length data)
  ^ u32 0 ^ u32 3 ^ u32 0 ^ u32 height ^ u32 width ^ u32 8 ^ u32 0

let runs ~name ~data ~width ~height ~palette =
  (* The sizes are at 48 and 52 of 64 bytes. *)
  header ~name ~data ~width ~height
  ^ data
  ^ String.make (16 + (4 * height)) '\000'
  ^ u32 palette

let rows ~name ~data ~width ~height ~palette =
  header ~name ~data ~width ~height ^ data ^ u32 palette

(* One palette, whose colour n is n. *)
let wad pictures =
  let colours =
    String.init 512 (fun i -> if i mod 2 = 0 then Char.chr (i / 2) else '\000')
  in
  String.make 400 '\000' ^ u32 1 ^ colours ^ String.make 13 '\000'
  ^ u32 (List.length pictures)
  ^ String.concat "" pictures

let map tiles =
  String.concat "\r\n"
    ([ "{"; ";* a comment"; "MAPDIMXY 4,2"; "MAPTABPOLYS"; "{" ]
    @ ("\tPOLY \"HOUSE\",1,2,0,10,0,1\t\t;Nombre" :: tiles)
    @ [ "}"; "}" ])

(* Squares 100 wide unless told, four across and three down, each of the height, surface and
   flags given for its place, from the top left. *)
let sectors ?(side = 100) squares =
  let point n = Printf.sprintf "%d %d" (n mod 5 * side) (n / 5 * side) in
  let square n (slope, surface, flags) =
    let corner = (n / 4 * 5) + (n mod 4) in
    Printf.sprintf "4 %s %d 0 0 %d\n%d\n%d\n%d\n%d\n" slope surface flags corner
      (corner + 1) (corner + 6) (corner + 5)
  in
  String.concat "\n"
    (("20" :: List.init 20 point)
    @ (string_of_int (List.length squares) :: List.mapi square squares)
    @ [ "0"; "1"; "1 ZONE"; "0 3" ])
