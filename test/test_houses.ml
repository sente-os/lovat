(* The houses a map has that its mission's script does not name. *)

module Mission = Play.Mission
module Volumes = Formats.Volumes
module World = Play.World

(* 80 wide. *)
let volume ?(x = 250) ?(y = 150) name =
  {
    Volumes.name;
    x;
    y;
    bottom = 0;
    height = 80;
    outline = Corners [ (-40, -40); (40, -40); (40, 40); (-40, 40) ];
    tiles = [];
  }

let map volumes = { Volumes.width = 400; height = 300; volumes }
let swap volume = { Volumes.volume; pictures = []; only = None }

let buildings ?(mission = Mission.empty) volumes =
  List.filter_map
    (fun (one : Mission.one) ->
      match one.role with
      | Station { ruin; falls_to; _ } ->
          Some
            ( one.name,
              List.map (fun (swap : Volumes.swap) -> swap.volume) ruin,
              List.length falls_to )
      | Commando | Soldier _ | Barrel | Vehicle _ | House _ | Decoy | Thing _
      | Dog _ | Device _ | Wagon _ | Scenery ->
          None)
    (Play.Houses.add (map volumes) mission).ones

let found = Alcotest.(list (triple string (list string) int))

let test_names () =
  let volumes =
    List.map volume
      [ "ARBOL01"; "CASA02B"; "CASA02A"; "CASA02EXP1"; "CASA01"; "CASETA" ]
  in
  Alcotest.check found "each by its first part"
    [ ("CASA01", [ "CASA01" ], 4); ("CASA02A", [ "CASA02A"; "CASA02B" ], 4) ]
    (buildings volumes);
  let mission =
    { Mission.empty with falls = [ swap "CASETA" ]; strong = [ "CASA01" ] }
  in
  Alcotest.check found "what the script adds, and one that is strong"
    [
      ("CASETA", [ "CASETA" ], 4);
      ("CASA01", [ "CASA01" ], 1);
      ("CASA02A", [ "CASA02A"; "CASA02B" ], 4);
    ]
    (buildings ~mission volumes);
  let its_own =
    Arena.one ~name:"RADIO"
      (Station
         {
           shape = Ring 10.;
           radius = 150.;
           damage = 200;
           lasts = 50;
           ruin = [ swap "casa01" ];
           falls_to = [];
           blast = By_house;
           sends = None;
           after = None;
           relays = None;
         })
      0. 0.
  in
  Alcotest.check found "what the script has already is left to it"
    [ ("RADIO", [ "casa01" ], 0) ]
    (buildings
       ~mission:{ Mission.empty with ones = [ its_own ] }
       [ volume "CASA01" ])

(* A barrel beside its wall, shot at, and a man who hides in it. *)
let test_blown_up () =
  let door =
    Arena.one
      (House
         {
           hides = true;
           jail = false;
           reserve = 0;
           building = Some "CASA01";
           box = (-15, -55, 31, 50);
         })
      250. 195.
  in
  let ones =
    [
      Arena.green_beret 30. 100.;
      Arena.marine 200. 250.;
      door;
      Arena.barrel 120. 100.;
    ]
  in
  let mission =
    Play.Houses.add (map [ volume "CASA01" ]) { Mission.empty with ones }
  in
  let world =
    Arena.world ~things:[ ("COMANDO", [ "IT_PISTOLA" ]) ] mission.ones
  in
  let hidden = World.after 120. (World.enter world 1 ~house:2 ~run:false) in
  let shot =
    World.after 60.
      (World.use (Arena.holding "IT_PISTOLA" hidden) 0 ~on:3 ~run:false)
  in
  Alcotest.(check bool) "he is in it" true (Arena.alive hidden 1);
  Alcotest.(check (list string))
    "the map shows it a ruin" [ "CASA01" ]
    (List.map (fun (swap : Volumes.swap) -> swap.volume) (World.ruins shot));
  Alcotest.(check bool) "and whoever was in it dies" false (Arena.alive shot 1)

(* Four sleepers' pictures along a line, and the two that are blown up. *)
let test_sleepers () =
  let tile x =
    {
      Volumes.x;
      y = 100;
      width = 50;
      height = 100;
      from_x = 0;
      from_y = 0;
      picture = "Viatren.bmp";
      hidden = false;
      mirrored = x = 150;
      flipped = false;
      light = false;
    }
  in
  let line =
    { (volume "BASE1") with tiles = List.map tile [ 0; 50; 100; 150 ] }
  in
  let sleeper ?(volume = "Base1") x =
    let at = Formats.Place.on_ground (x, 150) in
    Arena.device
      (Hollow
         {
           sends = None;
           change =
             Some
               {
                 (swap volume) with
                 pictures = [ ("VIATREN.BMP", Some "VIAEXPL.BMP") ];
               };
         })
      at.x at.y
  in
  let only ones =
    List.map
      (fun (one : Mission.one) ->
        match one.role with
        | Device { does = Hollow { change = Some { only; _ }; _ }; _ } ->
            Option.map
              (fun ({ x; y; mirrored } : Volumes.one_tile) -> (x, y, mirrored))
              only
        | Device _ | Station _ | Commando | Soldier _ | Barrel | Vehicle _
        | House _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
            None)
      (Play.Sleepers.add (map [ line ]) { Mission.empty with ones }).ones
  in
  Alcotest.(check (list (option (triple int int bool))))
    "each has the picture it is in the middle of"
    [ Some (50, 100, false); Some (150, 100, true); None ]
    (only [ sleeper 70; sleeper 180; sleeper ~volume:"NONE" 70 ])

let () =
  let case name test = Alcotest.test_case name `Quick test in
  Alcotest.run "houses"
    [
      ("a house", [ case "its name" test_names; case "blown up" test_blown_up ]);
      ("a sleeper", [ case "its picture" test_sleepers ]);
    ]
