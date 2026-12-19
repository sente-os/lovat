type standing = Calling | Open | Over

type t = {
  socket : Unix.file_descr;
  mutable standing : standing;
  mutable unsent : string list;  (** the last first *)
  mutable sending : string;  (** what the last try left *)
  mutable sent : int;  (** of it *)
  come : Buffer.t;  (** of a line that has not ended *)
}

type door = Unix.file_descr

let port = 21998

let close t =
  match t.standing with
  | Over -> ()
  | Calling | Open -> (
      t.standing <- Over;
      match Unix.close t.socket with
      | () -> ()
      | exception Unix.Unix_error _ -> ())

(* Small words are to go at once, not to be gathered. *)
let line socket standing =
  Unix.set_nonblock socket;
  (match Unix.setsockopt socket TCP_NODELAY true with
  | () -> ()
  | exception Unix.Unix_error _ -> ());
  {
    socket;
    standing;
    unsent = [];
    sending = "";
    sent = 0;
    come = Buffer.create 4096;
  }

let told (code, _, _) = Unix.error_message code

let open_door ?(port = port) () =
  match Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 with
  | exception Unix.Unix_error (a, b, c) -> Error (told (a, b, c))
  | socket -> (
      match
        Unix.setsockopt socket SO_REUSEADDR true;
        Unix.bind socket (ADDR_INET (Unix.inet_addr_any, port));
        Unix.listen socket 8;
        Unix.set_nonblock socket
      with
      | () -> Ok socket
      | exception Unix.Unix_error (a, b, c) ->
          Unix.close socket;
          Error (told (a, b, c)))

let come_in door =
  match Unix.accept ~cloexec:true door with
  | socket, _ -> Some (line socket Open)
  | exception Unix.Unix_error _ -> None

let close_door door =
  match Unix.close door with () -> () | exception Unix.Unix_error _ -> ()

(* Nothing is sent: the system only says from where it would be. The address is
   one that is kept for examples. *)
let own_address () =
  match Unix.socket ~cloexec:true PF_INET SOCK_DGRAM 0 with
  | exception Unix.Unix_error _ -> None
  | socket ->
      let address =
        match
          Unix.connect socket
            (ADDR_INET (Unix.inet_addr_of_string "192.0.2.1", 9));
          Unix.getsockname socket
        with
        | ADDR_INET (address, _) -> Some (Unix.string_of_inet_addr address)
        | ADDR_UNIX _ -> None
        | exception Unix.Unix_error _ -> None
      in
      close_door socket;
      address

let may_be_address = function '0' .. '9' | '.' -> true | _ -> false

let call ?(port = port) address =
  match Unix.inet_addr_of_string address with
  | exception Failure _ -> Error "that is no address"
  | address -> (
      match Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 with
      | exception Unix.Unix_error (a, b, c) -> Error (told (a, b, c))
      | socket -> (
          let t = line socket Calling in
          match Unix.connect socket (ADDR_INET (address, port)) with
          | () ->
              t.standing <- Open;
              Ok t
          | exception
              Unix.Unix_error ((EINPROGRESS | EWOULDBLOCK | EAGAIN), _, _) ->
              Ok t
          | exception Unix.Unix_error (a, b, c) ->
              close t;
              Error (told (a, b, c))))

(* A call is answered, or refused, once something could be sent. *)
let answered t =
  match Unix.select [] [ t.socket ] [] 0. with
  | _, [], _ -> ()
  | _, _ :: _, _ -> (
      match Unix.getsockopt_error t.socket with
      | None -> t.standing <- Open
      | Some _ -> close t)
  | exception Unix.Unix_error _ -> close t

let rec send_on t =
  if t.sent < String.length t.sending then
    match
      Unix.single_write_substring t.socket t.sending t.sent
        (String.length t.sending - t.sent)
    with
    | count ->
        t.sent <- t.sent + count;
        send_on t
    | exception Unix.Unix_error ((EWOULDBLOCK | EAGAIN | EINTR), _, _) -> ()
    | exception Unix.Unix_error _ -> close t
  else if not (List.is_empty t.unsent) then (
    t.sending <- String.concat "" (List.rev t.unsent);
    t.sent <- 0;
    t.unsent <- [];
    send_on t)

let send t value =
  match t.standing with
  | Over -> ()
  | Calling -> t.unsent <- (Play.Form.to_string value ^ "\n") :: t.unsent
  | Open ->
      t.unsent <- (Play.Form.to_string value ^ "\n") :: t.unsent;
      send_on t

(* The lines that have ended, the last first. *)
let take_lines t bytes count ~longest found =
  let rec go from found =
    match Bytes.index_from_opt bytes from '\n' with
    | Some at when at < count ->
        Buffer.add_subbytes t.come bytes from (at - from);
        let line = Buffer.contents t.come in
        Buffer.clear t.come;
        go (at + 1) (line :: found)
    | Some _ | None ->
        Buffer.add_subbytes t.come bytes from (count - from);
        found
  in
  let found = go 0 found in
  if
    Buffer.length t.come > longest
    || List.exists (fun line -> String.length line > longest) found
  then close t;
  found

let receive t ~longest =
  (match t.standing with Calling -> answered t | Open | Over -> ());
  let bytes = Bytes.create 65536 in
  let rec read found =
    match t.standing with
    | Calling | Over -> found
    | Open -> (
        match Unix.read t.socket bytes 0 (Bytes.length bytes) with
        | 0 ->
            close t;
            found
        | count -> read (take_lines t bytes count ~longest found)
        | exception Unix.Unix_error ((EWOULDBLOCK | EAGAIN | EINTR), _, _) ->
            found
        | exception Unix.Unix_error _ ->
            close t;
            found)
  in
  let lines = List.rev (read []) in
  (match t.standing with Open -> send_on t | Calling | Over -> ());
  let rec values found = function
    | [] -> List.rev found
    | line :: rest -> (
        match Play.Form.of_string line with
        | Some value -> values (value :: found) rest
        | None ->
            close t;
            List.rev found)
  in
  values [] lines

let is_open t = match t.standing with Open -> true | Calling | Over -> false
let is_over t = match t.standing with Over -> true | Calling | Open -> false
