module People = State.People

(* On a wall he goes on to its end first, and from there. *)
let go_from_wall (t : State.t) n places =
  match State.find t n with
  | Some { climbs = Some { foot; top; up; _ }; dead = false; _ } ->
      let from = if up then top else foot in
      let legs =
        Option.value
          (List.find_map (Ground.way_over t.ground ~from) places)
          ~default:[]
      in
      State.change t n (fun body -> { body with legs; errand = None })
  | Some _ | None -> t

(* A diver goes straight, and no further than the water. *)
let dives (t : State.t) n =
  match State.find t n with
  | Some { cover = Some { under = `Water; _ }; dead = false; _ } -> true
  | Some _ | None -> false

let dive_to (t : State.t) n at =
  State.change t n (fun body -> { body with bound = Some at; errand = None })

let sent (t : State.t) numbers ~run ~water places =
  let t = Doors.order_out t numbers ~run places in
  let t =
    match water with
    | Some at ->
        List.fold_left
          (fun t n -> if dives t n then dive_to t n at else t)
          t numbers
    | None -> t
  in
  let t = List.fold_left (fun t n -> go_from_wall t n places) t numbers in
  let rides n =
    match State.find t n with
    | Some { rides = Some _; _ } -> true
    | Some { rides = None; _ } | None -> false
  in
  let aboard, afoot = List.partition rides numbers in
  let aboard = List.filter (fun n -> Option.is_some (State.ours t n)) aboard in
  List.fold_left
    (fun t n -> Vehicles.go_by_vehicle t n ~run ~water places)
    (Moves.walk t afoot ~run places)
    aboard

(* Whether he is on his way, or there already. *)
let obeys (t : State.t) n ~water places =
  match State.find t n with
  | None -> false
  | Some body -> (
      match (body.indoors, body.rides) with
      | Some stay, _ -> Option.is_some stay.out
      | None, Some (vehicle, _) -> (
          match State.find t vehicle with
          | Some vehicle -> Option.is_some vehicle.bound
          | None -> false)
      | None, None ->
          Walk.moving body.man.walk
          || (not (List.is_empty body.legs))
          || Option.is_some body.climbs
          || (Option.is_some body.cover && Option.is_some body.bound)
          || List.exists
               (fun at ->
                 State.distance at (State.place body) <= 2. *. State.wide)
               (Option.to_list water @ places))

let go (t : State.t) numbers ~run ?water places =
  let t = sent t numbers ~run ~water places in
  List.fold_left
    (fun t n ->
      match State.find t n with
      | Some body when State.is_ours body && State.acts body ->
          Harm.answer t n ~run
            (if obeys t n ~water places then Voice.Goes else Refuses)
      | Some _ | None -> t)
    t numbers

(* Down beside him, and its switch in his hand. *)
let leave_decoy (t : State.t) n (body : State.body) =
  match State.beside t body with
  | None -> Harm.refuse t n
  | Some at ->
      let number =
        match People.max_binding_opt t.bodies with
        | Some (last, _) -> last + 1
        | None -> 0
      in
      State.change
        {
          t with
          bodies = People.add number (State.body_of (State.decoy at)) t.bodies;
        }
        n
        (fun body ->
          Kit.swap_things body ~out:Kit.decoy ~into:[ Kit.decoy_off ])

let turn_decoy (t : State.t) n ~on =
  let turned body =
    if State.is_decoy body then { body with sounds = on } else body
  in
  let out, into =
    if on then (Kit.decoy_off, Kit.decoy_on) else (Kit.decoy_on, Kit.decoy_off)
  in
  State.change
    { t with bodies = People.map turned t.bodies }
    n
    (fun body -> Kit.swap_things body ~out ~into:[ into ])

let hide (t : State.t) n under =
  let name, lasts, again =
    match under with
    | `Snow -> ("CAMUFLARSE", Float.infinity, false)
    | `Water -> ("BUCEAR", Float.infinity, true)
  in
  State.change t n (fun body ->
      let body = State.still body in
      {
        body with
        errand = None;
        held = None;
        legs = [];
        bound = None;
        man = Order.stand_up body.man;
        cover = Some { under; since = 0; hidden = false };
        doing = Some { name; since = 0.; lasts; again };
      })

(* Water all round him, not only under his feet. *)
let in_water (t : State.t) (body : State.body) =
  let from = State.place body in
  List.for_all (Ground.afloat t.ground)
    (from
    :: List.map
         (fun angle -> State.towards from ~angle ~far:State.wide)
         [ 0.; 90.; 180.; 270. ])

let come_out (t : State.t) n (body : State.body) =
  match body.cover with
  | None -> t
  | Some { under = `Water; _ }
    when Option.is_none (Ground.stands t.ground (State.place body) ~step:35.) ->
      Harm.refuse t n
  | Some { under = `Water | `Snow; _ } ->
      State.change t n (fun body ->
          { body with cover = None; doing = None; bound = None; errand = None })

(* Into the water before him, or as near to that as there is room. *)
let launch (t : State.t) n (body : State.body) =
  let packed =
    People.fold
      (fun number (its : State.body) found ->
        match (its.packed_by, its.man.role) with
        | Some by, Vehicle vehicle when Int.equal by n -> Some (number, vehicle)
        | (Some _ | None), _ -> found)
      t.bodies None
  in
  let from = State.place body in
  let fits vehicle angle =
    let reach = State.girth vehicle in
    let at = State.towards from ~angle ~far:(reach +. State.wide +. 1.) in
    let afloat angle =
      Ground.afloat t.ground (State.towards at ~angle ~far:reach)
    in
    if
      Ground.afloat t.ground at
      && List.for_all afloat [ 0.; 60.; 120.; 180.; 240.; 300. ]
      && Ground.clear t.ground ~from at
    then Some (at, angle)
    else None
  in
  let ahead = Walk.angle body.man.walk in
  let ways =
    List.concat_map
      (fun n ->
        let turn = 11.25 *. float_of_int n in
        [ ahead +. turn; ahead -. turn ])
      (List.init 17 Fun.id)
  in
  let found =
    if Ground.afloat t.ground from && Option.is_none body.rides then
      Option.bind packed (fun (number, vehicle) ->
          Option.map
            (fun (at, angle) -> (number, at, angle))
            (List.find_map (fits vehicle) ways))
    else None
  in
  match found with
  | None -> Harm.refuse t n
  | Some (number, at, angle) ->
      let t =
        State.change t number (fun its ->
            State.play "INFLAR" 20.
              {
                its with
                man = { its.man with walk = Walk.standing at ~angle };
                carried = false;
                packed_by = None;
                dead = false;
                burns = None;
                life = its.full;
              })
      in
      State.say
        (State.change t n (fun body ->
             let body =
               State.standing
                 (Kit.swap_things body ~out:Kit.dinghy ~into:[])
                 ~angle
             in
             State.play "LANZABARCA" 9. { body with held = None }))
        n Voice.Does

(* Beside him, in the first place round him that is free. *)
let lay (t : State.t) n (body : State.body) kind =
  match (Kit.packed t n kind, State.beside t body) with
  | thing :: _, Some at when Option.is_none body.rides ->
      State.say
        (State.change t n (fun body ->
             let angle = State.facing (State.place body) at in
             let body =
               State.play "PONEBOMBA" 14. (State.standing body ~angle)
             in
             {
               body with
               man = Order.stand_up body.man;
               held = None;
               errand = None;
               deed = Some (14, Lays (thing, at));
             }))
        n Voice.Does
  | _ :: _, _ | [], _ -> Harm.refuse t n

(* What is used as soon as it is taken, where he has it: [None], it is held. *)
let at_once (t : State.t) n (body : State.body) thing =
  let is it = String.equal thing it && Kit.has body it in
  let does t = Some (State.say t n Voice.Does) in
  if String.equal thing Kit.photograph then
    match (body.indoors, Vehicles.get_out t n ~towards:[]) with
    | Some _, _ -> does (Doors.order_out t [ n ] ~run:false [])
    | None, Some t -> does t
    | None, None -> Some (Harm.refuse t n)
  else if is Kit.decoy then does (leave_decoy t n body)
  else if is Kit.decoy_off then does (turn_decoy t n ~on:true)
  else if is Kit.decoy_on then does (turn_decoy t n ~on:false)
  else if is Kit.camouflage then
    Some
      (if Ground.snow t.ground (State.place body) && Option.is_none body.rides
       then State.say (hide t n `Snow) n Voice.Does
       else Harm.refuse t n)
  else if is Kit.dinghy then Some (launch t n body)
  else if
    List.exists (String.equal thing)
      [ Kit.time_bomb; Kit.remote_bomb; Kit.trap ]
  then Some (if State.busy body then t else lay t n body thing)
  else if String.equal thing Kit.detonator then
    match Kit.waiting t with
    | oldest :: _ ->
        does (State.change t oldest (fun its -> { its with fuse = true }))
    | [] -> Some t
  else if String.equal thing Kit.uniform then
    Some
      (State.change t n (fun body ->
           match body.uniform with
           | Folded -> { body with uniform = Wanted }
           | Without | Wanted | Worn -> body))
  else if is Kit.diving_gear then
    Some
      (if in_water t body && Option.is_none (Harm.shelter t body) then
         let t = State.change t n (fun body -> { body with rides = None }) in
         State.say (hide t n `Water) n Voice.Does
       else Harm.refuse t n)
  else None

let in_hand (t : State.t) n tool =
  match State.ours t n with
  | None -> t
  | Some _ ->
      let t = State.drop t n in
      State.change t n (fun body ->
          let body = { body with held = tool; errand = None } in
          match Option.bind tool Kit.gun with
          | Some { draw; _ } ->
              State.play draw (float_of_int Kit.drawing)
                { body with rest = Int.max Kit.drawing body.rest }
          | None -> body)

let take (t : State.t) n tool =
  match (State.find t n, tool) with
  | Some ({ cover = Some { under; _ }; dead = false; _ } as body), _ -> (
      match (under, tool) with
      | _, None -> come_out t n body
      | `Water, Some thing when String.equal thing Kit.diving_gear ->
          come_out t n body
      | (`Water | `Snow), Some _ -> t)
  | _, None -> in_hand t n None
  | _, Some thing -> (
      match State.ours t n with
      | None -> t
      | Some body -> (
          match at_once t n body thing with
          | Some t -> t
          | None -> State.say (in_hand t n tool) n Voice.Does))

let is_dinghy (body : State.body) =
  match body.man.role with
  | Mission.Vehicle { drive = Rowed; explodes = None; _ } -> true
  | Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let can_fold (t : State.t) n (body : State.body) target =
  let in_it =
    People.exists
      (fun _ (other : State.body) ->
        Option.fold other.rides ~none:false ~some:(fun (its, _) ->
            Int.equal its target)
        && State.acts other)
      t.bodies
  in
  match State.find t target with
  | Some its ->
      String.equal body.man.name "LANCHERO"
      && is_dinghy its && State.there its && (not in_it)
      && Option.fold its.folds ~none:true ~some:(fun (_, by) -> by = n)
  | None -> false

let can_lift (body : State.body) target =
  let is name = String.equal body.man.name name in
  State.there target
  && Option.is_none body.carries
  &&
  match Kit.kind_of target with
  | Some kind ->
      List.exists (String.equal kind) body.owns && Option.is_none target.burns
  | None ->
      (is "COMANDO" && (State.is_barrel target || State.is_decoy target))
      || ((is "COMANDO" || is "ESPIA") && target.dead && State.is_soldier target)

(* What he walks up to and takes, each once. *)
let can_collect (body : State.body) (target : State.body) =
  let owns thing = List.exists (String.equal thing) body.owns in
  State.there target && target.set
  &&
  match target.man.role with
  | Mission.Thing Uniform -> Option.is_some body.man.disguise
  | Thing (Box (Rounds { weapon; _ })) -> owns weapon
  | Thing (Box Bombs) -> owns Kit.time_bomb || owns Kit.remote_bomb
  | Thing (Bomb _ | Trap)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let collect (t : State.t) n ~from ~run =
  match (State.ours t n, State.find t from) with
  | Some ({ rides = None; _ } as body), Some target
    when can_collect body target && not (State.busy body) ->
      Harm.answer
        (State.change t n (fun body ->
             { body with legs = []; errand = Some (Collect, from, run) }))
        n ~run Voice.Does
  | Some _, _ | None, _ -> t

(* Whom he can talk to: not a gunner, who never leaves his gun. *)
let can_distract (body : State.body) (target : State.body) =
  State.disguised body && State.acts target
  &&
  match target.man.role with
  | Mission.Soldier { weapon = Nest; _ } -> false
  | Soldier _ -> true
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let wounded (body : State.body) =
  State.is_ours body && State.acts body && body.life < body.full

let heal (t : State.t) n ~whom =
  let t =
    State.change t whom (fun body ->
        { body with life = Int.min body.full (body.life + 34) })
  in
  State.change t n (fun body ->
      let body = { body with uses = body.uses - 1 } in
      if body.uses > 0 then body
      else
        { (Kit.swap_things body ~out:Kit.first_aid ~into:[]) with held = None })

let enter (t : State.t) n ~house ~run =
  match (State.ours t n, State.find t house) with
  | ( Some { rides = None; carries = None; _ },
      Some ({ man = { role = House { hides = true; _ }; _ }; _ } as its) )
    when State.there its ->
      Harm.answer
        (State.change t n (fun body ->
             {
               body with
               legs = [];
               errand = Some (Enter, house, run);
               bound = None;
             }))
        n ~run Voice.Does
  | Some { rides = None; carries = Some _; _ }, Some _ -> Harm.refuse t n
  | _, _ -> t

let use (t : State.t) n ~on ~run =
  match (State.ours t n, State.find t on) with
  | Some ({ held = Some tool; _ } as body), Some target
    when not (State.busy body) -> (
      let sent errand =
        Harm.answer
          (State.change t n (fun body ->
               { body with legs = []; errand = Some (errand, on, run) }))
          n ~run Voice.Does
      in
      match Kit.gun tool with
      | None when String.equal tool Kit.first_aid ->
          if not (wounded target) then t
          else if Int.equal on n then heal t n ~whom:on
          else sent Heal
      | Some gun ->
          if target.dead then t else Kit.shoot t n body tool gun on target
      | None ->
          if
            (String.equal tool Kit.knife || String.equal tool Kit.syringe)
            && State.is_soldier target && State.acts target
          then sent Stab
          else if String.equal tool Kit.insignia && can_distract body target
          then sent Talk
          else if
            String.equal tool Kit.hand
            && (can_lift body target || can_fold t n body on)
          then
            (* He never runs to a barrel. *)
            Harm.answer
              (State.change t n (fun body ->
                   {
                     body with
                     legs = [];
                     errand =
                       Some (Lift, on, run && not (State.is_barrel target));
                   }))
              n ~run Voice.Does
          else t)
  | _, _ -> t

let embark (t : State.t) n ~vehicle ~run =
  match (State.ours t n, State.find t vehicle) with
  | None, Some ({ man = { role = Vehicle _; _ }; _ } as its) when dives t n ->
      State.change t n (fun body ->
          {
            body with
            errand = Some (Board, vehicle, false);
            bound = Some (State.place its);
          })
  | Some { rides = None; _ }, Some { man = { role = Vehicle _; _ }; _ } ->
      Harm.answer
        (State.change t n (fun body ->
             {
               body with
               legs = [];
               errand = Some (Board, vehicle, run);
               bound = None;
             }))
        n ~run Voice.Does
  | _, _ -> t

let work (t : State.t) n ~on ~run =
  match (State.ours t n, State.find t on) with
  | Some ({ rides = None; _ } as body), Some its
    when Machines.can_work body its && not (State.busy body) ->
      Harm.answer
        (State.change t n (fun body ->
             {
               body with
               legs = [];
               errand = Some (Work, on, run);
               bound = None;
             }))
        n ~run Voice.Does
  | Some _, _ | None, _ -> t

let climb (t : State.t) n walls ~run =
  match State.ours t n with
  | Some ({ rides = None; indoors = None; climbs = None; _ } as body)
    when Moves.climber body && not (State.busy body) -> (
      let from = State.place body in
      match List.find_map (Ground.up_or_down t.ground ~from) walls with
      | None -> Harm.refuse t n
      | Some legs ->
          let halted (body : State.body) =
            let angle = Walk.angle body.man.walk in
            let walk = Walk.standing (State.place body) ~angle in
            {
              body with
              man = { body.man with walk };
              legs;
              errand = None;
              bound = None;
            }
          in
          Harm.answer (State.change t n halted) n ~run Voice.Goes)
  | Some _ | None -> t

(* Whoever drives it aims its gun; at a gun that stands, whoever is at it. *)
let fire (t : State.t) n ~at =
  match Option.bind (State.ours t n) (Vehicles.vehicle_of t) with
  | Some (number, its, { turret = Some { shot = Torpedo; _ }; _ }, _)
    when Guns.torpedoes_left its = 0 ->
      Harm.refuse t number
  | Some (number, _, { turret = Some _; _ }, _) -> Guns.aim t number at
  | Some (_, _, { turret = None; _ }, _) | None -> t

let has_gun (t : State.t) n =
  match Option.bind (State.ours t n) (Vehicles.vehicle_of t) with
  | Some (_, _, { turret = Some _; drive = Fixed _; _ }, _) -> Some `Stands
  | Some (_, _, { turret = Some _; _ }, _) -> Some `Goes
  | Some (_, _, { turret = None; _ }, _) | None -> None
