type t = (string * string) list

let key_length = 4

let line text =
  let text =
    match String.index_opt text '#' with
    | Some remark -> String.sub text 0 remark
    | None -> text
  in
  let length = String.length text in
  if length < key_length then None
  else
    let key = String.sub text 0 key_length in
    if String.contains key ' ' then None
    else
      let rest = String.sub text key_length (length - key_length) in
      Some (key, String.trim rest)

let of_string s = List.filter_map line (String.split_on_char '\n' s)

let find t key =
  Option.map snd (List.find_opt (fun (k, _) -> String.equal k key) t)
