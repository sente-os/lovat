module Mission = Play.Mission
module State = Play.State
module Volumes = Formats.Volumes
module World = Play.World

let place = Arena.place
let one = Arena.one
let near = Arena.near

let found (t : State.t) n =
  match State.find t n with
  | Some body -> body
  | None -> Alcotest.fail "nobody is there"

let at t n = State.place (found t n)

(* {1 Boats} *)

let boat ?turret ?(explodes = None) ?(drive = Mission.Rowed) name x y =
  one ~name
    (Vehicle
       {
         drive;
         speed = 5.;
         fast = 10.;
         outline = Round 30.;
         covered = false;
         crushes = None;
         explodes;
         called = "";
         needs = Some "BALSA";
         turret;
         shares = false;
         fittings = [];
         seats =
           [
             { ahead = 15.; aside = 0.; out = 30. };
             { ahead = -15.; aside = 6.; out = -60. };
           ];
       })
    x y

(* Water all over, which lies 60 down. *)
let low_water = Arena.ground (List.init 12 (fun _ -> ("0 0 -60", 1, 384)))

let inside name (one : Mission.one) =
  { one with duty = { one.duty with inside = Some name } }

let test_crew () =
  let t =
    State.make low_water ~objectives:[]
      [
        inside "BARCA" (Arena.green_beret 0. 0.);
        inside "BARCA" (Arena.marine 0. 0.);
        boat "BARCA" 200. 150.;
      ]
  in
  let seat n = Option.map snd (found t n).rides in
  Alcotest.(check (list (option int)))
    "he who can row has the first seat" [ Some 1; Some 0 ]
    (List.map seat [ 0; 1 ])

let test_afloat () =
  let t = State.make low_water ~objectives:[] [ boat "BARCA" 200. 150. ] in
  Alcotest.check near "it lies on the water, wherever the file has it" (-60.)
    (at t 0).z

(* {1 Torpedoes} *)

let tubes =
  {
    Mission.shot = Torpedo;
    rests = 0;
    nearest = 0.;
    farthest = 1000.;
    looks = "";
    ahead = 0.;
    above = 0.;
    stops = true;
  }

let sunk_by_one =
  Some
    {
      Mission.shots = None;
      falls_to = [ By_bomb ];
      burning = 10;
      reach = 0.;
      harm = 0;
    }

let rec ticks n f t = if n = 0 then t else ticks (n - 1) f (f t)
let struck (body : State.body) = body.fuse || Option.is_some body.burns

let test_torpedo () =
  let submarine =
    {
      (boat ~drive:Submarine ~turret:tubes "SUBMARINO" 50. 150.) with
      rounds = [ ("TORPEDO", 1) ];
    }
  in
  let t =
    State.make low_water ~objectives:[]
      [ submarine; boat ~explodes:sunk_by_one "BARCA" 350. 150. ]
  in
  let tick t = Play.Guns.run_torpedoes (Play.Guns.on t 0 (found t 0)) in
  let fired = ticks 2 tick (Play.Guns.aim t 0 (at t 1)) in
  Alcotest.(check int) "it is on its way" 1 (List.length fired.torpedoes);
  Alcotest.(check int)
    "and was the last" 0
    (Play.Guns.torpedoes_left (found fired 0));
  Alcotest.(check bool)
    "the other is whole until it is there" true
    (not (struck (found (ticks 20 tick fired) 1)));
  let hit = ticks 40 tick fired in

  Alcotest.(check int) "it is gone" 0 (List.length hit.torpedoes);
  Alcotest.(check bool) "and the other with it" true (struck (found hit 1))

(* {1 Aeroplanes} *)

let plane flight = boat ~drive:(Flown flight) "JUNKER" 300. 150.

let flies flight ~gone =
  let mission =
    {
      Mission.empty with
      escape = Some { Mission.vehicle = "JUNKER"; point = None };
    }
  in
  let t =
    State.make Arena.open_field ~objectives:[] ~mission [ plane flight ]
  in
  let tick (t : State.t) = Play.Flights.on t 0 (found t 0) in
  let waits = ticks gone tick t in
  Alcotest.check near "it waits until they leave" 300. (at waits 0).x;
  at (ticks gone tick { t with leaving = Some 1000 }) 0

let test_up () =
  let after gone = flies Straight_up ~gone in
  Alcotest.check near "first up" 300. (after 25).x;
  Alcotest.check near "by 3 a tick" 75. (after 25).z;
  Alcotest.check near "then along" 250. (after 35).x

let test_take_off () =
  let flight =
    Mission.Along
      { run = 10; fast = 10.; climb = 2.; highest = 9.; no_further = 100. }
  in
  let after gone = flies flight ~gone in
  Alcotest.check near "a tenth of its speed in the first tick" 299. (after 1).x;
  Alcotest.check near "it runs along the ground" 0. (after 10).z;
  Alcotest.check near "55 to its full speed" 245. (after 10).x;
  Alcotest.check near "then climbs" 2. (after 11).z;
  Alcotest.check near "as high as it goes" 9. (after 20).z;
  Alcotest.(check bool) "and no further" true ((after 100).x >= 100.)

(* {1 Ladders} *)

let test_ladder () =
  let top = { (place 250. 150.) with z = 100. } and bottom = place 150. 150. in
  let ladder =
    one ~name:"ESCALA"
      (Device
         {
           does = Ladder { bottom; top; hangs = false };
           explodes = None;
           slide = None;
         })
      0. 0.
  in
  let t = State.make Arena.open_field ~objectives:[] [ ladder ] in
  let places = Play.Machines.places t (found t 0) in
  let offers (end_ : Formats.Place.t) =
    List.exists
      (fun spot ->
        State.distance spot end_ < 1. && Float.abs (spot.z -. end_.z) < 1.)
      places
  in
  Alcotest.(check (pair bool bool))
    "from either end" (true, true)
    (offers bottom, offers top)

(* A thing that its own file puts in its place, and not the mission's. *)
let test_place_of_its_kind () =
  let script =
    {|.FASE0000 [ .PATRULLAS [ ] .ELEMENTOS [
    [ .CLASS MACRO .MACRO ESCALERA .TOKEN ESCALA ] ] ]|}
  in
  let macro = function
    | "ESCALERA" ->
        Some
          {|.XYZ [ 0 0 0 ] .ACCIONES [ [ acEscala [ .DESENRROLLADA 1
            .PUNTOBAJO [ 10 20 0 ] .PUNTOALTO [ 10 10 90 ] ] ] ]|}
    | _ -> None
  in
  match Mission.of_string ~macro script with
  | Error error -> Alcotest.fail (Mission.error_to_string error)
  | Ok { ones; _ } ->
      Alcotest.(check (list string))
        "the ladder is there" [ "ESCALA" ]
        (List.map (fun (one : Mission.one) -> one.name) ones)

(* {1 The ship of mission 5} *)

let test_ship () =
  let mission = { Mission.empty with number = 5 } in
  let t = State.make low_water ~objectives:[] ~mission [] in
  let t = Play.Rules.heard t (Event { name = "AGUB"; to_ = None }) in
  Alcotest.(check bool) "it sinks" true (Option.is_some t.sinks);
  Alcotest.(check (list int))
    "and blows up, piece by piece"
    (List.init 8 (fun n -> 15 + (12 * n)))
    (List.sort Int.compare (List.map fst t.later))

let test_lower () =
  match
    Volumes.of_string (Made.map [ "TILE 1,2,3,4,5,6,0,\"floor.RLE\",\"X L\"" ])
  with
  | Error error -> Alcotest.fail (Volumes.error_to_string error)
  | Ok map ->
      let tops (map : Volumes.t) =
        List.concat_map
          (fun (volume : Volumes.volume) ->
            List.map (fun (tile : Volumes.tile) -> tile.y) volume.tiles)
          map.volumes
      in
      let lower names = tops (Volumes.lower map names ~by:7) in
      Alcotest.(check (list int))
        "by seven pixels"
        (List.map (( + ) 7) (tops map))
        (lower [ "house" ]);
      Alcotest.(check (list int))
        "and nothing else" (tops map) (lower [ "SHIP" ])

(* {1 The wire of mission 3} *)

let test_polygons () =
  let text = "4 FRIE1 1 ALAM\r\n0 100\r\n0 20\n100 50\n100 130\n\n" in
  match Formats.Polygons.of_string text with
  | Error error -> Alcotest.fail (Formats.Polygons.error_to_string error)
  | Ok [ part ] ->
      Alcotest.(check (list bool))
        "within its slanting sides"
        [ true; false; true; false ]
        (List.map
           (Formats.Polygons.holds part)
           [ (50, 60); (50, 20); (90, 120); (10, 120) ]);
      Alcotest.(check bool)
        "not where it ends early" true
        (Result.is_error (Formats.Polygons.of_string "4 FRIE1 1 ALAM\n0 1\n"))
  | Ok parts -> Alcotest.failf "%d of them" (List.length parts)

(* A wall of shut ground between two fields, and a fence on it. *)
let fence_map =
  let fence x =
    Printf.sprintf "TILE %d,0,85,140,0,0,0,\"ALAM0000.RLE\",\"   \"" x
  in
  Made.map [ fence 100; fence 185 ]

let with_fences current =
  match Volumes.of_string fence_map with
  | Error error -> Alcotest.fail (Volumes.error_to_string error)
  | Ok map ->
      let all =
        {
          Formats.Polygons.name = "FRIE1";
          kind = 1;
          corners = [ (0, 0); (180, 0); (180, 200); (0, 200) ];
        }
      in
      let mission =
        Play.Fences.add map [ all ]
          {
            Mission.empty with
            ones = [ { (Arena.green_beret 150. 50.) with name = "ARTIFIC" } ];
            trips =
              (if current then
                 [
                   {
                     Mission.called = "TRP1";
                     at = (0., 0.);
                     whom = [];
                     event = "ELEC";
                     one_way = true;
                     its_own = true;
                   };
                 ]
               else []);
          }
      in
      let t =
        World.make Arena.open_field ~objectives:[]
          ~knapsacks:
            [ ("ARTIFIC", [ { Mission.kind = "IT_ALICATE"; at_hand = true } ]) ]
          ~mission mission.ones
      in
      (map, t)

let test_fence () =
  let cut current ~with_ =
    let map, t = with_fences current in
    let t = World.work (World.take t 0 with_) 0 ~on:1 ~run:true in
    (map, World.ruins (World.after 200. t))
  in
  let cutters = Some "IT_ALICATE" in
  let _, t = with_fences false in
  Alcotest.(check int)
    "a panel is there, and the one beyond is not" 2
    (List.length (World.people t));
  Alcotest.(check int)
    "not by hand" 0
    (List.length (snd (cut false ~with_:None)));
  Alcotest.(check int)
    "nor with the current on" 0
    (List.length (snd (cut true ~with_:cutters)));
  let map, ruins = cut false ~with_:cutters in
  Alcotest.(check (list string))
    "a hole in that one alone"
    [ "ALMR0000.RLE"; "ALAM0000.RLE" ]
    (List.concat_map
       (fun (volume : Volumes.volume) ->
         List.map (fun (tile : Volumes.tile) -> tile.picture) volume.tiles)
       (Volumes.swap map ruins).volumes)

let test_siren () =
  let shut = State.make Arena.open_field ~objectives:[] [] in
  (* As a game that was kept when it began. *)
  let kept = Play.Keep.write { shut with siren = Some 0 } ~from:shut in
  match World.read kept ~from:(Arena.world []) with
  | None -> Alcotest.fail "it can't be read"
  | Some t ->
      let sounds ticks = Option.is_some (World.siren (World.after ticks t)) in
      Alcotest.(check (list bool))
        "for 25 seconds" [ true; true; false ]
        (List.map sounds [ 1.; 490.; 510. ])

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "machines"
    [
      ("boats", [ case "who rows" test_crew; case "on the water" test_afloat ]);
      ("torpedoes", [ case "run and burst" test_torpedo ]);
      ( "aeroplanes",
        [ case "straight up" test_up; case "take off" test_take_off ] );
      ( "ladders",
        [
          case "both ends" test_ladder;
          case "where its file says" test_place_of_its_kind;
        ] );
      ("the ship", [ case "its end" test_ship; case "goes down" test_lower ]);
      ("wire", [ case "where it is" test_polygons; case "is cut" test_fence ]);
      ("the siren", [ case "dies away" test_siren ]);
    ]
