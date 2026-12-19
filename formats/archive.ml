module Files = Map.Make (String)

type t = string Files.t

type error =
  | Damaged of Input.error
  | Unknown_entry of { at : int; kind : int }

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Unknown_entry { at; kind } ->
      Printf.sprintf "the entry at byte %d is of an unknown kind, %d" at kind

let ( let* ) = Result.bind
let damaged result = Result.map_error (fun error -> Damaged error) result

(* An entry: 32 bytes of name, its kind, 3 bytes unused, its size, and where
   it begins; a folder's size is unused. *)
let name_length = 32
let entry_length = 44

let of_string s =
  (* A damaged archive could hold a folder within itself: each is read once. *)
  let seen = Hashtbl.create 16 in
  let rec folder files ~path at =
    if Hashtbl.mem seen at then Ok files
    else (
      Hashtbl.add seen at ();
      entries files ~path at)
  and entries files ~path at =
    let* kind = damaged (Input.piece s ~at:(at + name_length) ~length:1) in
    match kind with
    | "\255" -> Ok files
    | "\000" ->
        let* name = damaged (Input.name s ~at ~length:name_length) in
        let* length = damaged (Input.u32 s (at + 36)) in
        let* start = damaged (Input.u32 s (at + 40)) in
        let* file = damaged (Input.piece s ~at:start ~length) in
        entries (Files.add (path ^ name) file files) ~path (at + entry_length)
    | "\001" ->
        let* name = damaged (Input.name s ~at ~length:name_length) in
        let* start = damaged (Input.u32 s (at + 40)) in
        let* files = folder files ~path:(path ^ name ^ "/") start in
        entries files ~path (at + entry_length)
    | other -> Error (Unknown_entry { at; kind = Char.code other.[0] })
  in
  folder Files.empty ~path:"" 0

let find t path = Files.find_opt (String.uppercase_ascii path) t
let paths t = List.map fst (Files.bindings t)
