module Guns = Play.Guns
module Mission = Play.Mission
module State = Play.State

let place = Arena.place
let found = Arena.found

let turret ?(shot = Mission.Shell) ?(nearest = 0.) ?(farthest = 1000.)
    ?(stops = true) () =
  {
    Mission.shot;
    rests = 20;
    nearest;
    farthest;
    looks = "";
    ahead = 0.;
    above = 0.;
    stops;
  }

let bullets = Mission.Bullets { count = 11; arc = 7.5 }
let tank ?drive turret = Arena.vehicle ?drive ~turret "TANQUE" 1000. 1000.
let make ones = State.make Arena.wide_field ~objectives:[] ones

(* The gun, 0, for a tick, and whatever comes out of it. *)
let tick (t : State.t) =
  let t = { t with clock = t.clock + 1 } in
  let t = Guns.on t 0 (found t 0) in
  let t =
    match (found t 0).burst with
    | Some burst -> Guns.burst t 0 (found t 0) burst
    | None -> t
  in
  State.change t 0 (fun body -> { body with rest = Int.max 0 (body.rest - 1) })

let ticks n t = Arena.ticks n tick t
let harm t n = (found t n).State.full - (found t n).State.life
let fired (t : State.t) = List.length t.blasts

(* {1 How it turns} *)

let test_turns () =
  let t = Guns.aim (make [ tank (turret ()) ]) 0 (place 1000. 1500.) in
  let gun n = (found (ticks n t) 0).gun in
  Alcotest.check Arena.near "5 a tick" 50. (gun 10);
  Alcotest.(check int)
    "it does not shoot before it is there" 0
    (fired (ticks 17 t));
  Alcotest.(check int) "then it does, once" 1 (fired (ticks 60 t));
  Alcotest.check Arena.near "and points ahead again" 0. (gun 60);
  let west = Guns.aim (make [ tank (turret ()) ]) 0 (place 999. 999.) in
  Alcotest.(check bool)
    "by the shorter way" true
    ((found (ticks 3 west) 0).gun < 0.)

let test_stops () =
  let bound stops =
    let t = make [ tank (turret ~stops ()) ] in
    let t =
      State.change t 0 (fun body ->
          { body with bound = Some (place 3000. 1000.) })
    in
    Option.is_some
      (found (tick (Guns.aim t 0 (place 1000. 1500.))) 0).State.bound
  in
  Alcotest.(check (pair bool bool))
    "it stands to shoot, if it must" (false, true)
    (bound true, bound false)

(* {1 A shell} *)

let test_shell () =
  let t =
    make
      [
        tank (turret ());
        Arena.soldier 1500. 1000.;
        Arena.soldier 1540. 1000.;
        Arena.soldier 1600. 1000.;
      ]
  in
  let t = tick (Guns.aim t 0 (place 1500. 1000.)) in
  Alcotest.(check (list bool))
    "it is there at once, and harms within 60" [ true; true; false ]
    (List.map (fun n -> harm t n > 0) [ 1; 2; 3 ])

(* A wall from 100 to 200, between the gun at 50 and whom it shoots at. *)
let test_shell_stopped () =
  let wall =
    Arena.ground
      (List.init 12 (fun n ->
           if n mod 4 = 1 then ("0 0 300", 0, 384) else Arena.field))
  in
  let gun = Arena.vehicle ~turret:(turret ()) "TANQUE" 50. 150. in
  let shot ~at =
    let t =
      State.make wall ~objectives:[]
        [ gun; Arena.soldier 230. 150.; Arena.soldier 90. 150. ]
    in
    tick (Guns.aim t 0 at)
  in
  let bursts (t : State.t) =
    List.map (fun (blast : State.blast) -> blast.at.x) t.blasts
  in
  let t = shot ~at:(place 230. 150.) in
  Alcotest.(check (list (float 20.))) "it bursts before it" [ 90. ] (bursts t);
  Alcotest.(check (pair bool bool))
    "and harms who is there, and nobody behind" (true, false)
    (harm t 2 > 0, harm t 1 > 0);
  Alcotest.(check (list (float 1.)))
    "but a building it is aimed at is hit" [ 150. ]
    (bursts (shot ~at:(place 150. 150.)))

(* {1 How far} *)

let lands turret ?drive at =
  let t = ticks 60 (Guns.aim (make [ tank ?drive turret ]) 0 at) in
  match t.blasts with
  | [ blast ] -> blast.at
  | blasts -> Alcotest.failf "%d shots" (List.length blasts)

let close what (expected : Formats.Place.t) (at : Formats.Place.t) =
  Alcotest.(check (float 1.)) what 0. (State.distance expected at)

let test_reach () =
  let gun = turret ~nearest:200. ~farthest:800. () in
  close "no further than it can" (place 1800. 1000.)
    (lands gun (place 2500. 1000.));
  close "no nearer" (place 1200. 1000.) (lands gun (place 1050. 1000.));
  close "and between, where it aims" (place 1500. 1000.)
    (lands gun (place 1500. 1000.))

let test_held () =
  let fixed = Mission.Fixed { turns = 90. } in
  close "a gun that stands turns so far" (place 1000. 1500.)
    (lands (turret ()) ~drive:fixed (place 500. 1001.));
  close "a tank's goes round" (place 500. 1001.)
    (lands (turret ()) (place 500. 1001.))

(* {1 A burst} *)

let test_burst () =
  let t ~ours =
    let t =
      make
        [
          tank (turret ~shot:bullets ());
          Arena.green_beret 1300. 1000.;
          Arena.soldier 1300. 1000.;
          Arena.marine 1000. 1000.;
        ]
    in
    let t = if ours then Play.Vehicles.board t 3 ~vehicle:0 else t in
    ticks 1 (Guns.aim t 0 (place 1300. 1000.))
  in
  let left ~ours ~damage =
    match (found (t ~ours) 0).burst with
    | Some burst ->
        Alcotest.(check (pair int int))
          "bullets, and the harm of each" (11, damage)
          (burst.shots, burst.damage)
    | None -> Alcotest.fail "it does not fire"
  in
  left ~ours:false ~damage:30;
  left ~ours:true ~damage:100;
  let after ~ours = ticks 12 (t ~ours) in
  Alcotest.(check (pair bool bool))
    "theirs hits our men alone" (true, false)
    (harm (after ~ours:false) 1 > 0, harm (after ~ours:false) 2 > 0);
  Alcotest.(check (pair bool bool))
    "and ours theirs" (false, true)
    (harm (after ~ours:true) 1 > 0, harm (after ~ours:true) 2 > 0);
  Alcotest.(check bool)
    "it can be heard" true
    (not (List.is_empty (t ~ours:false).noises))

let test_rests () =
  let shots gun ~every =
    let rec go left t count =
      if left = 0 then count
      else
        let t = Guns.aim t 0 (place 1500. 1000.) in
        let before = (found t 0).State.rest in
        let t = tick t in
        go (left - 1) t (if (found t 0).rest > before then count + 1 else count)
    in
    Alcotest.(check int)
      "shots in 200 ticks" (200 / every)
      (go 200 (make [ tank gun ]) 0)
  in
  shots (turret ()) ~every:20

(* {1 A boat that is its own gunner} *)

let test_keeps_watch () =
  let boat =
    {
      (tank (turret ~shot:bullets ())) with
      job = Some Crew;
      watch =
        Some (Play.Watch.make { Play.Watch.usual with sweep = 0. } ~name:"boat");
    }
  in
  let aims ones change =
    let t = State.change (make (boat :: ones)) 1 change in
    Option.bind (found (Guns.keep_watch t 0 (found t 0)) 0).State.aims
      (fun ({ whom; _ } : State.shot_at) -> whom)
  in
  let ours = [ Arena.marine 1300. 1000.; Arena.green_beret 1200. 1000. ] in
  let check = Alcotest.(check (option int)) in
  check "at the nearest" (Some 2) (aims ours Fun.id);
  check "not at one who is dead" None
    (aims [ Arena.marine 1300. 1000. ] (fun body -> { body with dead = true }));
  check "nor at a prisoner" None
    (aims
       [ Arena.marine 1300. 1000. ]
       (fun body -> { body with captive = true }));
  check "nor behind it" None (aims [ Arena.marine 700. 1000. ] Fun.id)

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "guns"
    [
      ( "one that turns",
        [
          case "its pace" test_turns;
          case "it stands" test_stops;
          case "how far" test_reach;
          case "how far round" test_held;
          case "how often" test_rests;
        ] );
      ( "what it fires",
        [
          case "a shell" test_shell;
          case "a shell at a wall" test_shell_stopped;
          case "a burst" test_burst;
        ] );
      ("a boat's", [ case "keeps watch" test_keeps_watch ]);
    ]
