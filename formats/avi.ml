let ( let* ) = Result.bind

type t = {
  width : int;
  height : int;
  each : float;
  pictures : string array;
  sound : string option;
}

type error =
  | Damaged of Input.error
  | Not_a_film
  | Packed_another_way of string

let error_to_string = function
  | Damaged error -> Input.error_to_string error
  | Not_a_film -> "it is not a film"
  | Packed_another_way how ->
      Printf.sprintf "it is a film packed as %S, which is not known" how

let checked result = Result.map_error (fun error -> Damaged error) result

type chunk = { name : string; at : int; length : int }

(* The chunks between two places, with those of the lists among them in their
   place. One that the file ends within is not whole, and is left out. *)
let rec chunks s ~from ~until =
  if from + 8 > until then []
  else
    match (Input.piece s ~at:from ~length:4, Input.u32 s (from + 4)) with
    | Ok name, Ok length ->
        let at = from + 8 in
        let next = at + length + (length land 1) in
        let inner =
          if String.equal name "LIST" || String.equal name "RIFF" then
            chunks s ~from:(at + 4) ~until:(Int.min until (at + length))
          else if at + length <= until then [ { name; at; length } ]
          else []
        in
        List.rev_append (List.rev inner) (chunks s ~from:next ~until)
    | Ok _, Error _ | Error _, _ -> []

let u32_bytes n =
  let bytes = Bytes.create 4 in
  Bytes.set_int32_le bytes 0 (Int32.of_int n);
  Bytes.to_string bytes

let wave ~form pieces =
  let data = String.concat "" pieces in
  let chunk name body =
    String.concat ""
      [
        name;
        u32_bytes (String.length body);
        body;
        (if String.length body land 1 = 1 then "\000" else "");
      ]
  in
  let body =
    String.concat "" [ "WAVE"; chunk "fmt " form; chunk "data" data ]
  in
  String.concat "" [ "RIFF"; u32_bytes (String.length body); body ]

(* Each stream says what it is, then how: [strh] and [strf] by turns. *)
let rec streams s = function
  | ({ name = "strh"; _ } as head) :: { name = "strf"; at; length } :: rest -> (
      match
        (Input.piece s ~at:head.at ~length:4, Input.piece s ~at ~length)
      with
      | Ok kind, Ok form -> (kind, form) :: streams s rest
      | Ok _, Error _ | Error _, _ -> streams s rest)
  | _ :: rest -> streams s rest
  | [] -> []

let of_string s =
  let chunks = chunks s ~from:0 ~until:(String.length s) in
  let* head =
    Option.to_result ~none:Not_a_film
      (List.find_opt (fun { name; _ } -> String.equal name "avih") chunks)
  in
  let* micros = checked (Input.u32 s head.at) in
  let* width = checked (Input.u32 s (head.at + 32)) in
  let* height = checked (Input.u32 s (head.at + 36)) in
  let streams = streams s chunks in
  let numbered = List.mapi (fun n (kind, form) -> (n, kind, form)) streams in
  let stream wanted =
    List.find_opt (fun (_, kind, _) -> String.equal kind wanted) numbered
  in
  let* pictures_of, form =
    match stream "vids" with
    | Some (n, _, form) -> Ok (n, form)
    | None -> Error Not_a_film
  in
  let* how = checked (Input.piece form ~at:16 ~length:4) in
  let* () =
    if String.equal (String.lowercase_ascii how) "cvid" then Ok ()
    else Error (Packed_another_way how)
  in
  let pieces n =
    let number = Printf.sprintf "%02d" n in
    List.filter_map
      (fun { name; at; length } ->
        let its = String.starts_with ~prefix:number name in
        let is_data =
          String.ends_with ~suffix:"dc" name
          || String.ends_with ~suffix:"db" name
          || String.ends_with ~suffix:"wb" name
        in
        if its && is_data then Some (String.sub s at length) else None)
      chunks
  in
  if width <= 0 || height <= 0 || width > 4096 || height > 4096 then
    Error Not_a_film
  else
    Ok
      {
        width;
        height;
        each = float_of_int (Int.max 1 micros) /. 1e6;
        pictures = Array.of_list (pieces pictures_of);
        sound =
          Option.map (fun (n, _, form) -> wave ~form (pieces n)) (stream "auds");
      }
