type tip = { x : int; y : int; width : int; height : int; key : string }

let line text =
  let words =
    List.filter
      (fun word -> not (String.equal word ""))
      (String.split_on_char ' ' (String.trim text))
  in
  match words with
  | [ x; y; width; height; key ] -> (
      match List.filter_map int_of_string_opt [ x; y; width; height ] with
      | [ x; y; width; height ] -> Some { x; y; width; height; key }
      | _ -> None)
  | _ -> None

let of_string s = List.filter_map line (String.split_on_char '\n' s)
