module Device = Play.Device
module Ground = Play.Ground
module Machines = Play.Machines
module Mission = Play.Mission
module State = Play.State
module Walk = Play.Walk

let place = Arena.place
let found = Arena.found
let device = Arena.device

let make ?(ground = Arena.open_field) ones =
  State.make ground ~objectives:[] ones

(* A tick of everything that is there, and of nobody. *)
let tick (t : State.t) =
  let t = { t with clock = t.clock + 1; noises = [] } in
  State.People.fold
    (fun n _ t ->
      match State.find t n with
      | Some body when State.acts body -> Machines.on t n body
      | Some _ | None -> t)
    t.bodies t

let ticks n t = Arena.ticks n tick t
let part = (150., 150.)

let passable ?(part = part) (t : State.t) =
  Option.is_some
    (Ground.stands t.ground (place (fst part) (snd part)) ~step:35.)

(* Shut, as a mission has it that begins with it so. *)
let shut ?(part = part) (t : State.t) =
  {
    t with
    ground = Ground.opened t.ground (place (fst part) (snd part)) ~open_:false;
  }

let dead t n = (found t n).State.dead
let sends = Alcotest.(check (list string))
let is = Alcotest.(check bool)

(* {1 Switches and levers} *)

let test_switch () =
  let switch begins =
    make
      [
        device (Switch { on = Some "ACAL"; off = Some "DEAL"; begins }) 100. 50.;
        Arena.green_beret 90. 50.;
      ]
  in
  let work t = Machines.work t 1 ~on:0 in
  sends "on, then off" [ "ACAL"; "DEAL" ]
    (Arena.sent (work (work (switch false))));
  sends "one that begins on goes off first" [ "DEAL" ]
    (Arena.sent (work (switch true)))

let gate ?opens ?shuts ?(deadly = false) ?(unmasks = false) ?sends () =
  Device.Gate
    { part = Some part; sends; opens; shuts; deadly; unmasks; slides = false }

let test_works () =
  let t =
    shut
      (make
         [
           device ~name:"PALANCA" (Works "PUENTE") 10. 10.;
           device ~name:"PUENTE"
             (Bridge
                {
                  part = Some part;
                  out = place 150. 50.;
                  down = place 150. 150.;
                  speed = 1.4;
                })
             150. 50.;
           Arena.green_beret 20. 10.;
           Arena.soldier 350. 250.;
         ])
  in
  let pull t = Machines.work t 2 ~on:0 in
  let moving = ticks 40 (pull t) in
  is "not to be crossed while it moves" false (passable moving);
  let down = ticks 80 (pull t) in
  is "down, it is" true (passable down);
  Alcotest.(check (float 0.01))
    "and lies where it should" 150. (State.place (found down 1)).y;
  is "up again it is not" false (passable (ticks 1 (pull down)));
  let on_it =
    State.change down 3 (fun body ->
        {
          body with
          man =
            { body.man with walk = Walk.standing (place 150. 150.) ~angle:0. };
        })
  in
  is "it does not go up with someone on it" true
    (passable (ticks 100 (pull on_it)))

(* {1 Gates} *)

let test_gate () =
  let t =
    shut
      (make
         [
           device (gate ~sends:"FUGA" ()) 150. 100.; Arena.green_beret 100. 100.;
         ])
  in
  let opening = Machines.work t 1 ~on:0 in
  is "shut at first" false (passable (tick opening));
  sends "nothing yet" [] (Arena.sent (tick opening));
  let opened = ticks 100 opening in
  is "then open" true (passable opened);
  sends "and it says so once" [ "FUGA" ] (Arena.sent (ticks 50 opened));
  is "and shut again by another click" false
    (passable (tick (Machines.work opened 1 ~on:0)))

let test_gate_by_event () =
  let t =
    shut
      (make
         [
           device (gate ~opens:"ABVE" ~shuts:"CEVE" ()) 150. 100.;
           Arena.green_beret 100. 100.;
         ])
  in
  is "no man opens it" false (Machines.can_work (found t 1) (found t 0));
  let opened = ticks 100 (Machines.told t "ABVE") in
  is "its event does" true (passable opened);
  is "another does nothing" true
    (passable (ticks 100 (Machines.told opened "ANY")));
  is "and its other shuts it" false
    (passable (ticks 100 (Machines.told opened "CEVE")))

let test_under_it () =
  let after ~deadly =
    let t =
      make [ device (gate ~deadly ()) 150. 100.; Arena.green_beret 150. 150. ]
    in
    let t =
      ticks 100 (State.change t 0 (fun body -> { body with wants = true }))
    in
    ticks 100 (State.change t 0 (fun body -> { body with wants = false }))
  in
  let waits = after ~deadly:false in
  is "a gate waits for who is in it" true (passable waits && not (dead waits 1));
  let falls = after ~deadly:true in
  is "a portcullis does not" true (dead falls 1 && not (passable falls))

let test_unmasks () =
  let t =
    make
      [ device (gate ~unmasks:true ()) 150. 100.; Arena.green_beret 100. 100. ]
  in
  let t = State.change t 1 (fun body -> { body with uniform = Worn }) in
  Alcotest.(check bool)
    "the spy is seen for who he is" true
    (match (found (Machines.work t 1 ~on:0) 1).uniform with
    | Folded -> true
    | Without | Wanted | Worn -> false)

(* {1 Barriers} *)

let barrier ?(automatic = false) () =
  device ~name:"BARRERA"
    (Barrier
       {
         control = None;
         part = Some part;
         twin = None;
         automatic;
         volume = None;
       })
    150. 150.

let lifted t = State.change t 0 (fun body -> { body with wants = true })
let lowered t = State.change t 0 (fun body -> { body with wants = false })

let test_barrier () =
  let t = shut (make [ barrier (); Arena.soldier 350. 250. ]) in
  let up = ticks 100 (lifted t) in
  is "up, one can pass" true (passable up);
  is "down, nobody" false (passable (ticks 100 (lowered up)));
  let under =
    State.change up 1 (fun body ->
        {
          body with
          man =
            { body.man with walk = Walk.standing (place 150. 150.) ~angle:0. };
        })
  in
  is "it falls on nobody" true (passable (ticks 100 (lowered under)))

let test_horn () =
  let t =
    shut (make [ barrier ~automatic:true (); Arena.vehicle "CAMION" 350. 150. ])
  in
  is "it is down" false (passable (ticks 50 t));
  let honks (t : State.t) = { t with honks = [ 1 ] } in
  let up = Arena.ticks 100 (fun t -> tick (honks t)) t in
  is "a horn lifts it" true (passable up);
  let quiet = { up with honks = [] } in
  is "it stays a while" true (passable (ticks 29 quiet));
  is "and falls by itself" false (passable (ticks 60 quiet))

let test_broken_barrier () =
  let t = shut (make [ barrier () ]) in
  let far = Machines.break_barrier t (place 350. 150.) ~reach:60. in
  is "not from afar" false (passable far);
  let broken = Machines.break_barrier t (place 110. 150.) ~reach:60. in
  is "a lorry breaks it" true (passable broken);
  is "for good" true (passable (ticks 100 (lowered broken)))

let test_crossing () =
  let t name x =
    make
      [
        barrier ();
        device ~angle:0. (Crossing "BARRERA") 2000. 2000.;
        Arena.vehicle name x 2000.;
      ]
  in
  let wants name x = (found (tick (lifted (t name x))) 0).wants in
  Alcotest.(check (list bool))
    "it shuts for a train that is near, and for nothing else"
    [ false; false; true; true ]
    [
      wants "TREN" 1700.;
      wants "VAGON2" 2300.;
      wants "TREN" 1000.;
      wants "CAMION" 2000.;
    ]

(* {1 Telephones} *)

let test_telephone () =
  let t =
    make
      [
        device ~name:"TELEFONO1" (Telephone "TELEFONO2") 50. 50.;
        device ~name:"TELEFONO2" (Telephone "TELEFONO1") 350. 250.;
        Arena.green_beret 60. 50.;
      ]
  in
  let called = Machines.work t 2 ~on:0 in
  let rec heard left (t : State.t) all =
    if left = 0 then all
    else
      let next = tick t in
      heard (left - 1) next
        (List.map (fun (noise : State.noise) -> noise.by) next.noises @ all)
  in
  let all = heard 500 called [] in
  Alcotest.(check (pair int bool))
    "the other rings twenty times" (20, true)
    (List.length all, List.for_all (Int.equal 1) all);
  let stopped = Machines.work (ticks 50 called) 2 ~on:1 in
  Alcotest.(check int)
    "unless one stops it" 0
    (List.length (heard 500 stopped []))

(* {1 What blows up and burns} *)

let test_mine () =
  let mine ones = make (device Mine 150. 150. :: ones) in
  let set_off ones = (found (tick (mine ones)) 0).State.fuse in
  Alcotest.(check (list bool))
    "a man or a lorry on it, and nobody beside it"
    [ true; true; false; false ]
    [
      set_off [ Arena.soldier 155. 150. ];
      set_off [ Arena.vehicle "CAMION" 150. 150. ];
      set_off [ Arena.soldier 200. 150. ];
      set_off [ Arena.barrel 150. 150. ];
    ];
  let t = mine [ Arena.soldier 155. 150.; Arena.soldier 200. 150. ] in
  let t = Play.Harm.explode t 0 (found t 0) in
  Alcotest.(check (list bool))
    "it kills who treads on it alone" [ true; false ]
    [ dead t 1; dead t 2 ];
  is "and is gone" true (found t 0).gone

let test_petrol () =
  let t =
    make
      [
        device ~name:"GRIFO" (Works "GASOLINA") 50. 50.;
        device ~name:"GASOLINA"
          (Petrol
             {
               part = Some part;
               flames = [ (0., 0.); (10., 0.) ];
               sends = Some "BURN";
               shown_at = (0., 0.);
             })
          150. 150.;
        Arena.green_beret 60. 50.;
        Arena.soldier 150. 150.;
      ]
  in
  let shot t = Play.Harm.hit t 1 ~damage:30 Bullet in
  let lit t =
    let t = shot t in
    let pool = found t 1 in
    if pool.fuse then Play.Harm.explode t 1 pool else t
  in
  is "nothing to light while the tap is shut" false (found (lit t) 1).fuse;
  sends "and nobody is told" [] (Arena.sent (lit t));
  let pool = ticks 50 (Machines.work t 2 ~on:0) in
  let burning = lit pool in
  sends "lit, it says so" [ "BURN" ] (Arena.sent burning);
  let burnt = ticks 10 burning in
  is "who stands in it dies" true (dead burnt 3);
  is "and nobody can pass" false (passable burnt);
  is "it is in flames" false (List.is_empty burnt.flames);
  is "and the tap changes nothing" true
    (Option.is_some (found (ticks 10 (Machines.work burnt 2 ~on:0)) 1).burns)

let test_sleepers () =
  let sleeper x =
    device (Hollow { sends = Some "PRT1"; change = None }) x 150.
  in
  let t = make [ sleeper 100.; sleeper 140.; sleeper 180. ] in
  let t =
    Play.Harm.blast t 99 (place 150. 160.) ~by:By_bomb ~radius:200. ~damage:250
  in
  Alcotest.(check (list bool))
    "the nearest alone breaks" [ false; true; false ]
    (List.map (fun n -> (found t n).State.on) [ 0; 1; 2 ]);
  sends "and says so" [ "PRT1" ] (Arena.sent t);
  let again =
    Play.Harm.blast t 99 (place 150. 160.) ~by:By_bomb ~radius:200. ~damage:250
  in
  Alcotest.(check (list bool))
    "and then the next" [ false; true; true ]
    (List.map (fun n -> (found again n).State.on) [ 0; 1; 2 ])

(* {1 Prisons} *)

let captive (one : Mission.one) = { one with captive = true }

let test_cell () =
  let t =
    make
      [
        device ~name:"CARCEL"
          (Cell
             {
               gate = "PUERTA";
               entry = place 150. 200.;
               inside = place 300. 200.;
             })
          300. 200.;
        device ~name:"PUERTA" (gate ()) 150. 150.;
        captive (Arena.marine 310. 210.);
        Arena.green_beret 100. 100.;
      ]
  in
  is "they stay while its gate is shut" true (found (ticks 50 t) 2).captive;
  let t = ticks 100 (Machines.work t 3 ~on:0) in
  is "they are free once it is open" false (found t 2).captive

let test_jail () =
  let jail x =
    Arena.one
      (House
         {
           hides = false;
           jail = true;
           reserve = 0;
           building = None;
           box = (0, 0, 0, 0);
         })
      x 150.
  in
  let t =
    make
      [
        jail 100.;
        jail 300.;
        captive (Arena.marine 0. 0.);
        captive (Arena.marine 0. 0.);
        Arena.green_beret 100. 180.;
      ]
  in
  let put t n house =
    State.change t n (fun body ->
        { body with indoors = Some { house; spent = 0; out = None } })
  in
  let t = Machines.work (put (put t 2 0) 3 1) 4 ~on:0 in
  Alcotest.(check (pair bool bool))
    "those in it are free, and nobody in another" (false, true)
    ((found t 2).captive, (found t 3).captive);
  is "they come out" true
    (match (found t 2).indoors with
    | Some { out = Some _; _ } -> true
    | Some { out = None; _ } | None -> false)

(* {1 Ladders} *)

let test_ladder () =
  let bottom = place 150. 150. and top = { (place 160. 150.) with z = 100. } in
  let t hangs z =
    make
      [
        device (Ladder { bottom; top; hangs }) 0. 0.;
        Arena.green_beret 150. 150.;
      ]
    |> fun t ->
    State.change t 1 (fun body ->
        let at = { (if z > 0. then top else bottom) with Formats.Place.z } in
        { body with man = { body.man with walk = Walk.standing at ~angle:0. } })
  in
  let climbs t = not (List.is_empty (found t 1).State.legs) in
  let work t = Machines.work t 1 ~on:0 in
  is "one that hangs can be climbed" true (climbs (work (t true 0.)));
  let below = work (t false 0.) in
  is "one rolled up cannot, from below" false
    (climbs below || (found below 0).on);
  let above = work (t false 100.) in
  is "from above it is let down" true ((found above 0).on && not (climbs above));
  is "and then climbed" true (climbs (work above))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "machines that are worked"
    [
      ( "switches",
        [ case "on and off" test_switch; case "a bridge's lever" test_works ] );
      ( "gates",
        [
          case "by a man" test_gate;
          case "by an event" test_gate_by_event;
          case "on somebody" test_under_it;
          case "that unmask" test_unmasks;
        ] );
      ( "barriers",
        [
          case "up and down" test_barrier;
          case "by a horn" test_horn;
          case "run into" test_broken_barrier;
          case "before a train" test_crossing;
        ] );
      ("telephones", [ case "ring" test_telephone ]);
      ( "what blows up",
        [
          case "mines" test_mine;
          case "petrol" test_petrol;
          case "sleepers" test_sleepers;
        ] );
      ("prisons", [ case "a cell" test_cell; case "a jail" test_jail ]);
      ("ladders", [ case "rolled up" test_ladder ]);
    ]
