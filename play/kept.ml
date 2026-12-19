type slot = Quick | Together | Slot of int
type t = { mission : int; name : string; rest : Form.value }

let ( let* ) = Option.bind

(* What a file of these begins with, and which of their kinds it is. *)
let sign = "commandos-kept-1"

let first_line ~mission ~name =
  Form.to_string
    (List [ Word sign; Form.int.write mission; Form.word.write name ])

let read_first line =
  match Form.of_string line with
  | Some (List [ Word its; mission; Word name ]) when String.equal its sign ->
      let* mission = Form.int.read mission in
      Some (mission, name)
  | Some (List _ | Word _) | None -> None

let to_string { mission; name; rest } =
  String.concat "\n" [ first_line ~mission ~name; Form.to_string rest; "" ]

let of_string text =
  let* at = String.index_opt text '\n' in
  let* mission, name = read_first (String.sub text 0 at) in
  let* rest =
    Form.of_string (String.sub text (at + 1) (String.length text - at - 1))
  in
  Some { mission; name; rest }

let file ~folder slot =
  Filename.concat folder
    (match slot with
    | Quick -> "kept-quick"
    | Together -> "kept-together"
    | Slot n -> Printf.sprintf "kept-%d" (n + 1))

let save ~folder slot t = Settings.write (file ~folder slot) (to_string t)

let load ~folder slot =
  let path = file ~folder slot in
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Option.to_result (of_string text) ~none:(path ^ " can't be read")
  | exception Sys_error message -> Error message

let name ~folder slot =
  match In_channel.with_open_bin (file ~folder slot) In_channel.input_line with
  | Some line -> Option.map snd (read_first line)
  | None | (exception Sys_error _) -> None
