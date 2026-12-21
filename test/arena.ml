(* A small world to try things in: a field, and who is on it. *)

module Mission = Play.Mission
module World = Play.World
module Walk = Play.Walk

let place x y = { Formats.Place.x; y; z = 0. }
let field = ("0 0 0", 0, 384)
let rock = ("0 0 0", 0, 276)

let ground ?side ?pairs squares =
  match Formats.Sectors.of_string (Made.sectors ?side ?pairs squares) with
  | Ok sectors -> Play.Ground.of_sectors sectors
  | Error error -> Alcotest.fail (Formats.Sectors.error_to_string error)

let open_field = ground (List.init 12 (fun _ -> field))

(* What the original's scripts give each of them, mostly. *)
let skills_of = function
  | "LANCHERO" -> [ "BALSA" ]
  | "CONDUC" -> [ "TIERRA"; "ARMA_ESTATICA" ]
  | _ -> []

let one ?(name = "") ?(angle = 0.) ?watch role x y =
  {
    Mission.name;
    animation = "";
    role;
    gait = Walking;
    run = 6.;
    walk = Walk.standing (place x y) ~angle;
    watch;
    holds = [];
    rounds = [ ("IT_METRALLETA", 100) ];
    disguise = None;
    skills = skills_of name;
    duty = Mission.at_large;
    captive = false;
    job = None;
    tip = None;
    picked = None;
  }

let green_beret = one ~name:"COMANDO" Commando
let marine = one ~name:"LANCHERO" Commando

(* With his back to them, unless told. *)
let soldier ?(angle = 0.) x y =
  one ~angle
    ~watch:(Play.Watch.make { Play.Watch.usual with sweep = 0. } ~name:"one")
    (Soldier
       { temper = Nervous 50; leaves = true; weapon = Rifle; patrol = None })
    x y

let every_blast = Mission.[ By_bomb; By_little; By_shell; By_vehicle; By_house ]
let barrel = one Barrel

let station =
  one ~name:"RADIO"
    (Station
       {
         shape = Ring 10.;
         radius = 150.;
         damage = 200;
         lasts = 50;
         ruin = [];
         falls_to = every_blast;
         blast = By_house;
         sends = None;
         after = None;
         relays = None;
       })

(* Four thousand across and three thousand down, for what a mission does at a
   place of its own map. *)
let wide_field = ground ~side:1000 (List.init 12 (fun _ -> field))

let vehicle ?(drive = Mission.Driven { reverses = 110. }) ?(covered = true)
    ?(needs = Some "TIERRA") ?turret ?explodes ?crushes ?(speed = 5.) name x y =
  one ~name
    (Vehicle
       {
         drive;
         speed;
         fast = 10.;
         outline = Round 30.;
         covered;
         crushes;
         explodes;
         called = "";
         needs;
         turret;
         shares = false;
         fittings = [];
         seats =
           List.init 4 (fun n ->
               { Mission.ahead = 10. *. float_of_int n; aside = 0.; out = 90. });
       })
    x y

let device ?name ?angle does x y =
  one ?name ?angle (Device { does; explodes = None; slide = None }) x y

(* {1 One part of the world by itself} *)

let found (t : Play.State.t) n =
  match Play.State.find t n with
  | Some body -> body
  | None -> Alcotest.fail "nobody is there"

let rec ticks n f t = if n = 0 then t else ticks (n - 1) f (f t)

(* The events it has sent, in turn. *)
let sent (t : Play.State.t) =
  List.filter_map
    (fun (news : Play.State.news) ->
      match news with
      | Event { name; to_ = _ } -> Some name
      | Blown _ | Gone _ | Boarded _ -> None)
    (List.rev t.news)

let world ?(ground = open_field) ?(objectives = []) ?(things = []) ones =
  let item kind = { Mission.kind; at_hand = true } in
  let knapsacks =
    List.map (fun (man, kinds) -> (man, List.map item kinds)) things
  in
  World.make ground ~objectives ~knapsacks ones

let person world number =
  List.find_opt
    (fun (person : World.person) -> Int.equal person.number number)
    (World.people world)

let health world number =
  match person world number with Some { health; _ } -> health | None -> -1.

let alive world number =
  match person world number with Some { alive; _ } -> alive | None -> false

let at world number =
  match person world number with
  | Some { one; _ } -> Walk.at one.walk
  | None -> Alcotest.fail "nobody is there"

let heard world =
  List.map (fun (cue : World.cue) -> cue.sound) (World.cues world)

let near = Alcotest.float 0.001
let holding tool world = World.after 10. (World.take world 0 (Some tool))
