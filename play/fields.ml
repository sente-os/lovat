module Script = Formats.Script

let rec action items wanted =
  let is_it name = String.equal (String.uppercase_ascii name) wanted in
  match items with
  | Script.Word name :: Script.List fields :: _ when is_it name -> Some fields
  | Script.List inner :: rest -> (
      match action inner wanted with
      | Some fields -> Some fields
      | None -> action rest wanted)
  | Word _ :: rest -> action rest wanted
  | [] -> None

let number items name ~usual =
  Option.value (Script.number items name) ~default:usual

let whole items name ~usual =
  Float.to_int (number items name ~usual:(float_of_int usual))

let is_on items name = number items name ~usual:0. > 0.
let name items name = Option.map String.uppercase_ascii (Script.word items name)

let names items name =
  match Script.field items name with
  | Some (Word word) -> [ String.uppercase_ascii word ]
  | Some (List words) ->
      List.filter_map
        (function
          | Script.Word word -> Some (String.uppercase_ascii word)
          | List _ -> None)
        words
  | None -> []

let lists items name =
  List.filter_map
    (function Script.List items -> Some items | Word _ -> None)
    (Option.value (Script.list items name) ~default:[])

let pair items name =
  match Script.list items name with
  | Some (Word x :: Word y :: _) -> (
      match (float_of_string_opt x, float_of_string_opt y) with
      | Some x, Some y -> Some (x, y)
      | Some _, None | None, _ -> None)
  | _ -> None

let places items name =
  List.filter_map
    (fun place -> Script.place [ Script.Word ".XYZ"; List place ] "XYZ")
    (lists items name)

let rec pairs = function
  | Script.Word old :: Script.Word now :: rest ->
      let now =
        if String.equal (String.uppercase_ascii now) "NADA" then None
        else Some now
      in
      (old, now) :: pairs rest
  | _ :: _ | [] -> []

let pictures items name =
  pairs (Option.value (Script.list items name) ~default:[])
