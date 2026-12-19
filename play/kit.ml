module People = State.People

let pistol = "IT_PISTOLA"
let machine_gun = "IT_METRALLETA"
let harpoon = "IT_ARPON"
let knife = "IT_CUCHILLO"
let hand = "IT_MANO"
let rifle = "IT_MIRILLA"
let grenade = "IT_GRANADA"
let cutters = "IT_ALICATE"
let syringe = "IT_JERINGUILLALETAL"
let insignia = "IT_INSIGNIA"
let uniform = "IT_UNIFORME"
let time_bomb = "IT_BOMBATIEMPO"
let remote_bomb = "IT_CARTUCHO"
let detonator = "IT_ACTIVADOR"
let trap = "IT_CEPO"

type gun = {
  range : float;
  draw : string;
  shot : string;
  after : int;
  damage : int;
  harm : Harm.harm;
  spends : int;
  noise : (string * float) option;
}

let guns =
  [
    ( pistol,
      {
        range = 300.;
        draw = "DESENFUNDAPISTOLA";
        shot = "DISPARAPISTOLA";
        after = 1;
        damage = 40;
        harm = Bullet;
        spends = 1;
        noise = Some ("PISTOLA", 600.);
      } );
    ( rifle,
      {
        range = 1000.;
        draw = "DESENFUNDARIFLE";
        shot = "DISPARARIFLE";
        after = 10;
        damage = 100;
        harm = Bullet;
        spends = 1;
        noise = None;
      } );
    ( machine_gun,
      {
        range = 400.;
        draw = "DESENFUNDAMETRALLETA";
        shot = "DISPARAMETRALLETA";
        after = 10;
        damage = 100;
        harm = Bullet;
        spends = 5;
        noise = Some ("METRALL0", 400.);
      } );
    ( harpoon,
      {
        range = 200.;
        draw = "DESENFUNDAARPON";
        shot = "DISPARAARPON";
        after = 60;
        damage = 100;
        harm = Harpoon;
        spends = 1;
        noise = None;
      } );
  ]

let gun tool = List.assoc_opt tool guns

(* How long he draws: four to six ticks, by the man. *)
let drawing = 5

let on_ours (t : State.t) n f =
  match State.ours t n with
  | Some _ -> State.say (State.change t n f) n Voice.Does
  | None -> t

let lie_down (t : State.t) n =
  on_ours t n (fun body ->
      if Option.is_some body.carries then body
      else { body with man = Order.lie_down body.man })

let stand_up (t : State.t) n =
  on_ours t n (fun body -> { body with man = Order.stand_up body.man })

let decoy = "IT_SEGNUELO"
let decoy_off = "IT_ACTSENUELOOFF"
let decoy_on = "IT_ACTSENUELOON"
let camouflage = "IT_CAMUFLARSE"
let diving_gear = "IT_TRAJEBUZO"
let dinghy = "IT_BALSA"
let photograph = "IT_CARA"
let first_aid = "IT_BOTIQUIN"
let has (body : State.body) thing = List.exists (String.equal thing) body.things

let swap_things (body : State.body) ~out ~into =
  let kept =
    List.filter (fun thing -> not (String.equal thing out)) body.things
  in
  { body with things = into @ kept }

(* {1 What can run out} *)

(* These have as many shots as the mission says; the others never run out. *)
let left (body : State.body) tool =
  match List.assoc_opt tool body.rounds with
  | Some count -> Some count
  | None ->
      if List.exists (String.equal tool) [ rifle; machine_gun; grenade ] then
        Some 0
      else None

let lasts body tool ~for_:spent =
  Option.fold (left body tool) ~none:true ~some:(fun count -> count >= spent)

(* With none left he puts it away. *)
let spend (body : State.body) tool spent =
  match left body tool with
  | None -> body
  | Some count ->
      let count = Int.max 0 (count - spent) in
      let rounds = (tool, count) :: List.remove_assoc tool body.rounds in
      { body with rounds; held = (if count = 0 then None else body.held) }

let gain (body : State.body) tool more =
  let count = Option.value (left body tool) ~default:0 + more in
  {
    body with
    rounds = (tool, count) :: List.remove_assoc tool body.rounds;
    things = (if has body tool then body.things else tool :: body.things);
  }

(* What a thing is called in a knapsack. *)
let kind_of (its : State.body) =
  match its.man.role with
  | Mission.Thing (Bomb { fuse = Some _ }) -> Some time_bomb
  | Thing (Bomb { fuse = None }) -> Some remote_bomb
  | Thing Trap -> Some trap
  | Thing (Uniform | Box _)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Dog _ | Device _ | Wagon _ | Scenery ->
      None

let is_kind kind its = Option.equal String.equal (kind_of its) (Some kind)

let packed (t : State.t) n kind =
  List.filter_map
    (fun (number, (its : State.body)) ->
      if Option.equal Int.equal its.packed_by (Some n) && is_kind kind its then
        Some number
      else None)
    (People.bindings t.bodies)

(* His bombs that wait for the detonator, the oldest first. *)
let waiting (t : State.t) =
  List.map snd
    (List.sort
       (fun (a, _) (b, _) -> Int.compare a b)
       (List.filter_map
          (fun (number, (its : State.body)) ->
            match its.laid with
            | Some laid when State.there its && is_kind remote_bomb its ->
                Some (laid, number)
            | Some _ | None -> None)
          (People.bindings t.bodies)))

let count (t : State.t) n (body : State.body) thing =
  if List.exists (String.equal thing) [ time_bomb; remote_bomb; trap ] then
    Some (List.length (packed t n thing))
  else if String.equal thing first_aid then Some body.uses
  else if String.equal thing pistol then None
  else left body thing

let at_hand (t : State.t) n (body : State.body) =
  let worn =
    match body.uniform with Worn -> true | Without | Folded | Wanted -> false
  in
  let folded =
    match body.uniform with Folded | Wanted -> true | Without | Worn -> false
  in
  let shown thing =
    if String.equal thing uniform then folded
    else if String.equal thing insignia then worn
    else if String.equal thing detonator then not (List.is_empty (waiting t))
    else if List.exists (String.equal thing) [ time_bomb; remote_bomb; trap ]
    then not (List.is_empty (packed t n thing))
    else has body thing && lasts body thing ~for_:1
  in
  (* Not all that he comes to have is among those he owns: a decoy's switch. *)
  List.sort_uniq String.compare (List.filter shown (body.owns @ body.things))

(* {1 Shooting} *)

let in_reach (t : State.t) (body : State.body) (gun : gun) (target : State.body)
    =
  let from = State.place body and at = State.place target in
  State.distance from at <= gun.range && Ground.clear t.ground ~from at

let aims (t : State.t) n ~at =
  match (State.ours t n, State.find t at) with
  | Some body, Some target ->
      Option.map
        (fun gun ->
          if
            State.there target && (not target.dead)
            && in_reach t body gun target
          then `Yes
          else `No)
        (Option.bind body.held gun)
  | _, _ -> None

(* Five bullets, to both sides of him and at him: what stands where one comes
   down is hit, but none of the player's men. *)
let spray (t : State.t) (body : State.body) (target : State.body) =
  let from = State.place body and at = State.place target in
  let far = State.distance from at and ahead = State.facing from at in
  List.fold_left
    (fun (t : State.t) side ->
      let lands = State.towards from ~angle:(ahead +. side) ~far in
      People.fold
        (fun n other (t : State.t) ->
          if
            State.there other && (not other.dead)
            && (not (State.is_ours other))
            && State.distance lands (State.place other) <= State.wide
            && Ground.clear t.ground ~from (State.place other)
          then Harm.hit t n ~damage:100 Bullet
          else t)
        t.bodies t)
    t [ -10.; -5.; 0.; 5.; 10. ]

let shoot (t : State.t) n (body : State.body) tool (gun : gun) target_number
    (target : State.body) =
  if
    body.rest > 0
    || (not (in_reach t body gun target))
    || not (lasts body tool ~for_:gun.spends)
  then Harm.refuse t n
  else
    let from = State.place body in
    let t =
      State.change t n (fun body ->
          let body =
            State.standing body ~angle:(State.facing from (State.place target))
          in
          let body = State.play gun.shot 4. body in
          spend { body with rest = gun.after; errand = None } tool gun.spends)
    in
    let t =
      match gun.noise with
      | Some (sound, radius) ->
          State.noise (State.cue t sound from) ~by:n from radius
      | None ->
          if String.equal tool rifle then State.cue t "FRANDISP" from else t
    in
    if String.equal tool machine_gun then spray t body target
    else Harm.hit t target_number ~damage:gun.damage gun.harm

(* {1 Grenades} *)

let throwing = 12
let grenade_range = 300.

(* Over walls and houses: nothing between is in its way. *)
let throws (t : State.t) n ~at =
  match State.ours t n with
  | Some ({ held = Some tool; _ } as body) when String.equal tool grenade ->
      Some
        (if
           Option.is_none body.rides
           && State.distance (State.place body) at < grenade_range
         then `Yes
         else `No)
  | Some _ | None -> None

let throw (t : State.t) n ~at =
  match (throws t n ~at, State.find t n) with
  | Some `Yes, Some body when not (State.busy body) ->
      State.say
        (State.change t n (fun body ->
             let angle = State.facing (State.place body) at in
             let body =
               State.play "LANZAGRANADA" (float_of_int throwing)
                 (State.standing body ~angle)
             in
             spend
               {
                 body with
                 man = Order.stand_up body.man;
                 errand = None;
                 deed = Some (throwing, Throws at);
               }
               grenade 1))
        n Voice.Does
  | Some `No, _ -> Harm.refuse t n
  | Some `Yes, _ | None, _ -> t
