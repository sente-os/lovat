(* A game together, with no network between its computers. *)
module Command = Play.Command
module Form = Play.Form
module Message = Party.Message
module Host = Party.Host
module Guest = Party.Guest

let place = Arena.place

(* What goes over a wire is text. *)
let over_the_wire (form : 'a Form.t) message =
  match
    Option.bind (Form.of_string (Form.to_string (form.write message))) form.read
  with
  | Some message -> message
  | None -> Alcotest.fail "it can't be read"

type table = { host : Host.t; guests : (int * Guest.t) list }

let rec deliver table told =
  let tell guests (to_, message) =
    let message = over_the_wire Message.from_host message in
    List.map
      (fun (number, guest) ->
        match (to_ : Host.to_) with
        | One other when other <> number -> (number, guest)
        | One _ | All -> (number, Guest.told guest message))
      guests
  in
  { table with guests = List.fold_left tell table.guests told }

and say table number message =
  let host, told =
    Host.heard table.host number (over_the_wire Message.from_guest message)
  in
  deliver { table with host } told

let join ?(patience = 4) table name =
  let host, number = Host.came table.host in
  let table =
    { host; guests = table.guests @ [ (number, Guest.make ~patience) ] }
  in
  (say table number (Guest.hello ~name), number)

let opened () =
  let host, told = Host.make ~name:"ANNA" in
  deliver { host; guests = [ (Host.itself, Guest.make ~patience:0) ] } told

let guest table number = List.assoc number table.guests

let with_guest table number guest =
  {
    table with
    guests =
      List.map
        (fun (other, old) -> (other, if other = number then guest else old))
        table.guests;
  }

let load table world =
  List.fold_left
    (fun table (number, guest) ->
      let guest, ready = Guest.loaded guest world in
      say (with_guest table number guest) number ready)
    table table.guests

let state table () = Guest.state (guest table Host.itself)

(* A frame of the screen on every computer. *)
let frame ?(asleep = []) table ticks =
  let host, told =
    Host.after table.host ticks ~men:[ 0; 1 ] ~state:(state table)
  in
  let table = deliver { table with host } told in
  List.fold_left
    (fun table (number, guest) ->
      if List.exists (Int.equal number) asleep then table
      else
        match Guest.after guest ticks with
        | guest, None -> with_guest table number guest
        | guest, Some { tells; _ } ->
            List.fold_left
              (fun table message -> say table number message)
              (with_guest table number guest)
              tells)
    table table.guests

let rec frames ?asleep n table =
  if n = 0 then table else frames ?asleep (n - 1) (frame ?asleep table 0.4)

let sum table number = Message.digest (Guest.state (guest table number))

let field =
  Arena.world
    [ Arena.green_beret 50. 150.; Arena.marine 50. 50.; Arena.soldier 350. 20. ]

let begin_ ?(halts = false) ?state table =
  let host, told = Host.begin_ table.host ~halts ~state in
  deliver { table with host } told

(* Anna leads the Green Beret, and Boris the Marine. *)
let playing () =
  let table, boris = join (opened ()) "BORIS" in
  let host, told = Host.choose table.host (Some 3) in
  let table = load (deliver { table with host } told) field in
  let table = say table Host.itself (Lead { man = 0; on = true }) in
  let table = say table boris (Lead { man = 1; on = true }) in
  (begin_ table, boris)

let goes who x y =
  Message.Order
    (Go { who = [ who ]; run = true; water = None; places = [ place x y ] })

let names = Alcotest.(list string)

let test_players () =
  let table = opened () in
  let table, boris = join table "BORIS" in
  let players table number =
    List.map snd (Guest.players (guest table number))
  in
  Alcotest.check names "both know both" [ "ANNA"; "BORIS" ]
    (players table Host.itself);
  Alcotest.check names "the guest too" [ "ANNA"; "BORIS" ] (players table boris);
  let refused table number =
    match Guest.stage (guest table number) with
    | Refused why -> Some why
    | Outside | Gathering | Choosing _ | Playing _ -> None
  in
  let table, again = join table "BORIS" in
  Alcotest.(check bool)
    "one of a name" true
    (match refused table again with Some Name_in_use -> true | _ -> false);
  let full =
    List.fold_left
      (fun table name -> fst (join table name))
      table [ "C"; "D"; "E"; "F" ]
  in
  let full, last = join full "G" in
  Alcotest.(check bool)
    "no more than six" true
    (match refused full last with Some Full -> true | _ -> false);
  let host, told = Host.left table.host boris in
  Alcotest.check names "he leaves" [ "ANNA" ]
    (players (deliver { table with host } told) Host.itself)

let test_leaders () =
  let table, boris = join (opened ()) "BORIS" in
  let host, told = Host.choose table.host (Some 3) in
  let table = deliver { table with host } told in
  let ready table = Host.ready table.host ~men:[ 0; 1 ] in
  Alcotest.(check bool)
    "not loaded" true
    (match ready table with Error Loading -> true | _ -> false);
  let table = load table field in
  let table = say table Host.itself (Lead { man = 0; on = true }) in
  Alcotest.(check bool)
    "one man has no leader" true
    (match ready table with Error Not_all_led -> true | _ -> false);
  let table = say table boris (Lead { man = 0; on = true }) in
  Alcotest.(check (option string))
    "he is taken" (Some "ANNA")
    (Guest.leader (guest table boris) 0);
  let table = say table boris (Lead { man = 1; on = true }) in
  Alcotest.(check bool)
    "now they can" true
    (match ready table with Ok () -> true | Error _ -> false);
  let table = say table Host.itself (Lead { man = 0; on = false }) in
  let table = say table boris (Lead { man = 0; on = true }) in
  Alcotest.(check (list int))
    "left, and taken" [ 0; 1 ]
    (List.sort Int.compare (Guest.mine (guest table boris)))

let x_of table number man =
  match Guest.after (guest table number) 0. with
  | _, Some { world; _ } -> (Arena.at world man).x
  | _, None -> Alcotest.fail "no world"

let test_same_world () =
  let table, boris = playing () in
  let table = say table Host.itself (goes 0 250. 150.) in
  let table = say table boris (goes 1 250. 60.) in
  let table = say table boris (goes 0 50. 150.) in
  let table = frames 300 table in
  (* He is at most a tick behind, so both stand still by now. *)
  Alcotest.check (Alcotest.float 1.) "he went" 250. (x_of table boris 0);
  Alcotest.check (Alcotest.float 1.) "and he" 250. (x_of table Host.itself 1);
  Alcotest.(check string) "one world" (sum table Host.itself) (sum table boris)

let test_set_right () =
  let table, boris = playing () in
  let table = frames 50 table in
  (* His own computer has it otherwise. *)
  let wrong =
    Guest.told (guest table boris) (Tick [ Does { who = 1; deed = Lie_down } ])
  in
  let table = frames 20 (with_guest table boris wrong) in
  Alcotest.(check bool)
    "another world" false
    (String.equal (sum table Host.itself) (sum table boris));
  let table = frames 300 table in
  (* Held, so that he has gone through all he was told. *)
  let table = frames 10 (say table Host.itself Hold) in
  Alcotest.(check string) "set right" (sum table Host.itself) (sum table boris)

let test_hold () =
  let table, boris = playing () in
  let table = say table Host.itself (goes 0 250. 150.) in
  let table = frames 20 table in
  let held = say table boris Hold in
  Alcotest.(check (option string))
    "by him" (Some "BORIS")
    (Guest.held (guest held Host.itself));
  let there = x_of held Host.itself 0 in
  let held = frames 50 held in
  Alcotest.check (Alcotest.float 0.001) "nothing moves" there
    (x_of held Host.itself 0);
  let on = frames 50 (say held Host.itself Hold) in
  Alcotest.(check bool) "it goes on" true (x_of on Host.itself 0 > there +. 20.)

let test_slow () =
  let table, boris = playing () in
  let table = frames 400 ~asleep:[ boris ] table in
  Alcotest.check names "they wait" [ "BORIS" ]
    (Guest.waits_for (guest table Host.itself));
  let table = frames 60 table in
  Alcotest.check names "he is back" []
    (Guest.waits_for (guest table Host.itself));
  let host, told = Host.left table.host boris in
  let table = deliver { table with host } told in
  Alcotest.(check (option string))
    "gone, and his man free" None
    (Guest.leader (guest table Host.itself) 1)

let test_again () =
  let table, boris = playing () in
  let table = frames 200 (say table Host.itself (goes 0 250. 150.)) in
  let kept = state table () in
  let anew = frames 20 (begin_ table) in
  Alcotest.check (Alcotest.float 1.) "from the beginning" 50.
    (x_of anew boris 0);
  let back = frames 20 (begin_ ~state:kept anew) in
  Alcotest.check (Alcotest.float 1.) "and from there" 250. (x_of back boris 0)

(* His men are to be taken before it goes on. *)
let test_orphans () =
  let table, boris = playing () in
  let table = frames 20 (say table Host.itself (goes 0 250. 150.)) in
  let host, told = Host.left table.host boris in
  let table = deliver { table with host } told in
  (* The tick that had begun goes by. *)
  let table = frames 3 table in
  let there = x_of table Host.itself 0 in
  let table = frames 20 table in
  Alcotest.check (Alcotest.float 1.) "they stand" there
    (x_of table Host.itself 0);
  let table = say table Host.itself (Lead { man = 1; on = true }) in
  let table = frames 50 table in
  Alcotest.(check bool)
    "and go on" true
    (x_of table Host.itself 0 > there +. 20.)

let test_silent () =
  let table, boris = playing () in
  let table = frames 1400 ~asleep:[ boris ] table in
  Alcotest.(check bool)
    "he is out" true
    (match Guest.stage (guest table boris) with
    | Refused Too_slow -> true
    | Refused _ | Outside | Gathering | Choosing _ | Playing _ -> false);
  Alcotest.check names "and waited for no more" []
    (Guest.waits_for (guest table Host.itself))

(* Two processors differ in a number's last digits, which is no other world. *)
let test_digest () =
  let sum x = Message.digest (List [ Word "at"; Form.float.write x ]) in
  let same what a b = Alcotest.(check string) what (sum a) (sum b) in
  same "the last digit" (0.1 +. 0.2) 0.3;
  same "about nothing" (-1e-17) 0.;
  same "for ever" infinity infinity;
  Alcotest.(check bool)
    "a hundredth" false
    (String.equal (sum 120.5) (sum 120.51))

(* Every order there is. *)
let test_wire () =
  let at = place 1.5 (-2.25) in
  let deeds =
    Command.
      [
        Take (Some "IT_MANO");
        Take None;
        Lie_down;
        Stand_up;
        Use { on = 3; run = true };
        Throw at;
        Collect { from = 4; run = false };
        Embark { vehicle = 5; run = true };
        Enter { house = 6; run = true };
        Work { on = 7; run = false };
        Climb { walls = [ { foot = at; top = at } ]; run = true };
        Fire at;
      ]
  in
  let orders =
    Command.Go { who = [ 1; 2 ]; run = true; water = Some at; places = [ at ] }
    :: List.map (fun deed -> Command.Does { who = 1; deed }) deeds
  in
  let same a b = a = b in
  Alcotest.(check bool)
    "orders" true
    (List.for_all
       (fun order -> same order (over_the_wire Command.form order))
       orders);
  Alcotest.(check bool)
    "a name with a space in it" true
    (same
       (Message.Hello { version = 1; name = "ANNA (B) %" })
       (over_the_wire Message.from_guest
          (Hello { version = 1; name = "ANNA (B) %" })));
  Alcotest.(check bool)
    "nothing it doesn't know" true
    (List.for_all
       (fun text ->
         Option.is_none
           (Option.bind (Form.of_string text) Message.from_guest.read))
       [ "()"; "(order)"; "(order (1 fly))"; "(lead x true)"; "word" ])

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "party"
    [
      ( "together",
        [
          case "players" test_players;
          case "who leads whom" test_leaders;
          case "one world" test_same_world;
          case "set right" test_set_right;
          case "held" test_hold;
          case "a slow one" test_slow;
          case "his men" test_orphans;
          case "a silent one" test_silent;
          case "again" test_again;
          case "the same world" test_digest;
          case "on the wire" test_wire;
        ] );
    ]
