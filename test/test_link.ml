(* Two computers' line, both on this one. *)
module Link = Party.Link
module Form = Play.Form

let port = 21997
let longest = 1 lsl 24

let opened () =
  match Link.open_door ~port () with
  | Ok door -> door
  | Error why -> Alcotest.fail why

let called () =
  match Link.call ~port "127.0.0.1" with
  | Ok line -> line
  | Error why -> Alcotest.fail why

(* What nothing waits for is tried again, for a second at most. *)
let rec soon ?(tries = 1000) what f =
  match f () with
  | Some it -> it
  | None when tries > 0 ->
      ignore (Unix.select [] [] [] 0.001 : _ * _ * _);
      soon ~tries:(tries - 1) what f
  | None -> Alcotest.fail (what ^ " never came")

let test_line () =
  let door = opened () in
  let guest = called () in
  let long = String.make 3_000_000 'x' in
  let first = Form.List [ Word "hello"; Word "two\nlines" ] in
  let second = Form.List [ Word long ] in
  Link.send guest first;
  let host =
    soon "he" (fun () ->
        ignore (Link.receive guest ~longest : Form.value list);
        Link.come_in door)
  in
  let text = Alcotest.(list string) in
  let all_of line other =
    let found = ref [] in
    fun count ->
      soon "a message" (fun () ->
          ignore (Link.receive other ~longest : Form.value list);
          found := !found @ Link.receive line ~longest;
          if List.length !found >= count then
            Some (List.map Form.to_string !found)
          else None)
  in
  Link.send guest second;
  Alcotest.check text "both, in order"
    (List.map Form.to_string [ first; second ])
    (all_of host guest 2);
  Link.send host first;
  Alcotest.check text "and back" [ Form.to_string first ] (all_of guest host 1);
  Link.close host;
  soon "its end" (fun () ->
      ignore (Link.receive guest ~longest : Form.value list);
      if Link.is_over guest then Some () else None);
  Link.send guest first;
  Link.close_door door

let test_limits () =
  let door = opened () in
  let guest = called () in
  Link.send guest (Word (String.make 5000 'x'));
  let host =
    soon "he" (fun () ->
        ignore (Link.receive guest ~longest : Form.value list);
        Link.come_in door)
  in
  soon "its end" (fun () ->
      ignore (Link.receive host ~longest:1000 : Form.value list);
      if Link.is_over host then Some () else None);
  Link.close_door door

let test_nobody () =
  let guest = called () in
  soon "the refusal" (fun () ->
      ignore (Link.receive guest ~longest : Form.value list);
      if Link.is_over guest then Some () else None);
  Alcotest.(check bool) "no address" true (Result.is_error (Link.call "1.2.x"))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Alcotest.run "link"
    [
      ( "line",
        [
          case "both ways" test_line;
          case "too long" test_limits;
          case "nobody there" test_nobody;
        ] );
    ]
