module Archive = Formats.Archive

let ( let* ) = Result.bind

type t = { folder : string; archive : Archive.t }

let contents path =
  match In_channel.with_open_bin path In_channel.input_all with
  | bytes -> Ok bytes
  | exception Sys_error message -> Error message

(* Windows took no notice of case, and the game's files have names in both. *)
let rec within folder = function
  | [] -> Ok folder
  | name :: rest -> (
      let same other =
        String.equal
          (String.uppercase_ascii name)
          (String.uppercase_ascii other)
      in
      match Sys.readdir folder with
      | exception Sys_error message -> Error message
      | names -> (
          match List.find_opt same (Array.to_list names) with
          | Some found -> within (Filename.concat folder found) rest
          | None -> Error (Printf.sprintf "%s has no %s" folder name)))

let open_ folder =
  let* path = within folder [ "WARGAME.DIR" ] in
  let* bytes = contents path in
  let* archive =
    Result.map_error Archive.error_to_string (Archive.of_string bytes)
  in
  Ok { folder; archive }

let archive t = t.archive

let read t path =
  match Archive.find t.archive path with
  | Some bytes -> Ok bytes
  | None -> (
      match within t.folder (String.split_on_char '/' path) with
      | Ok file -> contents file
      | Error _ -> Error (Printf.sprintf "the game has no %s" path))

let find t path = Result.to_option (read t path)
