type t = string

let usual = ""

let may_have = function
  | 'A' .. 'Z' | '0' .. '9' | ' ' | '-' -> true
  | _ -> false

let named name =
  let name = String.uppercase_ascii (String.trim name) in
  if (not (String.equal name "")) && String.for_all may_have name then Some name
  else None

let name t = t

let folder ~home t =
  if String.equal t usual then home
  else Filename.concat (Filename.concat home "users") t

let is_known ~home t = Sys.file_exists (folder ~home t)
let file home = Filename.concat home "user"

let last ~home =
  match In_channel.with_open_bin (file home) In_channel.input_all with
  | text -> Option.value (named text) ~default:usual
  | exception Sys_error _ -> usual

let choose ~home t = Settings.write (file home) (t ^ "\n")
