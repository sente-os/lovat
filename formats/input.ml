type error = Truncated of { at : int; wanted : int }

let error_to_string (Truncated { at; wanted }) =
  Printf.sprintf "the file ends before byte %d, where %d bytes were expected" at
    wanted

let within s ~at ~length =
  at >= 0 && length >= 0 && at <= String.length s - length

let u16 s at =
  if within s ~at ~length:2 then Ok (String.get_uint16_le s at)
  else Error (Truncated { at; wanted = 2 })

let u32 s at =
  if within s ~at ~length:4 then
    Ok (Int32.to_int (String.get_int32_le s at) land 0xffff_ffff)
  else Error (Truncated { at; wanted = 4 })

let piece s ~at ~length =
  if within s ~at ~length then Ok (String.sub s at length)
  else Error (Truncated { at; wanted = length })

let name s ~at ~length =
  Result.map
    (fun field ->
      let text =
        match String.index_opt field '\000' with
        | Some stop -> String.sub field 0 stop
        | None -> field
      in
      String.uppercase_ascii text)
    (piece s ~at ~length)
