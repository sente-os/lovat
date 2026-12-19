(* A game together over this computer's own network. *)
module Session = Party.Session
module Guest = Party.Guest

let port = 21996
let place = Arena.place
let ok = function Ok it -> it | Error why -> Alcotest.fail why

let field =
  Arena.world
    [ Arena.green_beret 50. 150.; Arena.marine 50. 50.; Arena.soldier 350. 20. ]

(* Frames of both, until it is so, or for too long. *)
let rec both ?(tries = 4000) what so (anna, boris) =
  if so anna boris then (anna, boris)
  else if tries = 0 then Alcotest.fail (what ^ " never was")
  else (
    ignore (Unix.select [] [] [] 0.0005 : _ * _ * _);
    let anna, _ = Session.after anna 0.4 in
    let boris, _ = Session.after boris 0.4 in
    both ~tries:(tries - 1) what so (anna, boris))

let stage session = Guest.stage (Session.guest session)

let is_choosing session =
  match stage session with
  | Choosing _ -> true
  | Outside | Refused _ | Gathering | Playing _ -> false

let is_playing session =
  match stage session with
  | Playing _ -> true
  | Outside | Refused _ | Gathering | Choosing _ -> false

let x_of session man =
  Option.fold
    (Guest.world (Session.guest session))
    ~none:0.
    ~some:(fun world -> (Arena.at world man).x)

let together () =
  let anna = ok (Session.host ~port ~name:"ANNA" ()) in
  let boris = ok (Session.visit ~port ~name:"BORIS" "127.0.0.1") in
  let two session = List.length (Guest.players (Session.guest session)) = 2 in
  let anna, boris = both "two" (fun a b -> two a && two b) (anna, boris) in
  let anna = Session.choose anna (Some 3) in
  let anna, boris =
    both "the mission" (fun _ b -> is_choosing b) (anna, boris)
  in
  let anna = Session.loaded anna field and boris = Session.loaded boris field in
  let anna = Session.say anna (Lead { man = 0; on = true }) in
  let boris = Session.say boris (Lead { man = 1; on = true }) in
  let ready anna _ = Result.is_ok (Session.ready anna ~men:[ 0; 1 ]) in
  let anna, boris = both "ready" ready (anna, boris) in
  both "the game"
    (fun a b -> is_playing a && is_playing b)
    (Session.begin_ anna ~halts:false ~state:None, boris)

let test_play () =
  let anna, boris = together () in
  let boris =
    Session.say boris
      (Order
         (Go
            {
              who = [ 1 ];
              run = true;
              water = None;
              places = [ place 250. 60. ];
            }))
  in
  let there session = Float.abs (x_of session 1 -. 250.) < 1. in
  let anna, boris =
    both "his way" (fun a b -> there a && there b) (anna, boris)
  in
  Session.close boris;
  let alone a _ = List.length (Guest.players (Session.guest a)) = 1 in
  let anna, _ = both "his leaving" alone (anna, boris) in
  Alcotest.(check (list int))
    "his man is free" [ 1 ]
    (Guest.orphans (Session.guest anna));
  Session.close anna

let test_lost () =
  let anna, boris = together () in
  Session.close anna;
  let rec until_lost tries boris =
    if Session.is_lost boris then ()
    else if tries = 0 then Alcotest.fail "he never knows"
    else (
      ignore (Unix.select [] [] [] 0.001 : _ * _ * _);
      until_lost (tries - 1) (fst (Session.after boris 0.4)))
  in
  until_lost 1000 boris;
  Session.close boris

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Alcotest.run "session"
    [ ("session", [ case "played" test_play; case "lost" test_lost ]) ]
