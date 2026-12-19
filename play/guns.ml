module Place = Formats.Place
module People = State.People

let turret (body : State.body) =
  match body.man.role with
  | Mission.Vehicle { turret = Some turret; drive; _ } -> Some (turret, drive)
  | Vehicle { turret = None; _ }
  | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      None

(* One of the player's men is in it. *)
let taken (t : State.t) vehicle =
  List.exists
    (fun (n, _) -> Option.fold (State.find t n) ~none:false ~some:State.is_ours)
    (Vehicles.riders t vehicle)

(* One bullet of a burst, which goes across his aim from one side to the other.
   Each is as wide as 5 to each side, and lands up to 5 off, each way. *)
let burst (t : State.t) n (body : State.body)
    ({ aim; shots; left; arc; every = _; damage } as rest : State.burst) =
  let from = State.place body in
  let ours = State.is_ours body || taken t n in
  let side =
    if shots <= 1 then 0.
    else
      arc -. (2. *. arc *. float_of_int (left - 1) /. float_of_int (shots - 1))
  in
  let off way = float_of_int ((Hashtbl.hash (n, t.clock, way) mod 11) - 5) in
  let lands =
    let at =
      State.towards from
        ~angle:(State.facing from aim +. side)
        ~far:(State.distance from aim)
    in
    { at with x = at.x +. off `X; y = at.y +. off `Y }
  in
  let t =
    State.change t n (fun body ->
        {
          body with
          burst =
            (if left > 1 then Some { rest with left = left - 1 } else None);
        })
  in
  let meant other (body : State.body) =
    let friend = State.is_ours body || taken t other in
    State.is_barrel body || if ours then not friend else friend
  in
  People.fold
    (fun other body t ->
      if
        other <> n && State.outside body && State.acts body && meant other body
        && Option.is_none (Harm.shelter t body)
        && State.distance lands (State.place body)
           <= Harm.width body ~from:lands +. 5.
        && Ground.clear t.ground ~from (State.place body)
      then Harm.hit t other ~damage Bullet
      else t)
    t.bodies t

(* A shell is there at once, or at the first thing that stands in its way: not
   what it is aimed at, though the ground rises there. *)
let shell (t : State.t) n ~from at =
  let angle = State.facing from at and far = State.distance from at in
  let raised (place : Place.t) = { place with z = place.z +. 30. } in
  let steps = Int.max 1 (Float.to_int (far /. 20.)) in
  let part n = float_of_int n /. float_of_int steps in
  let between n =
    {
      (State.towards from ~angle ~far:(far *. part n)) with
      z = from.z +. (((at : Place.t).z -. from.z) *. part n);
    }
  in
  let gets_to place =
    let goes =
      if Ground.same_part t.ground at place then Ground.reached
      else Ground.flies
    in
    goes t.ground ~from:(raised from) (raised place)
  in
  let rec first n =
    if n >= steps then at
    else if gets_to (between (n + 1)) then first (n + 1)
    else between n
  in
  Harm.blast t n (first 1) ~by:By_shell ~radius:60. ~damage:100

(* {1 Torpedoes} *)

let torpedo = "TORPEDO"
let torpedo_speed = 8.

let torpedoes_left (body : State.body) =
  Option.value (List.assoc_opt torpedo body.rounds) ~default:0

(* It bursts on whatever it touches but the boat it is from, on a bank, and at
   the end of its way: that this is where it was aimed is a guess. *)
let run_torpedoes (t : State.t) =
  let touches by at (n, (body : State.body)) =
    n <> by && State.acts body && State.outside body
    && Option.is_none body.rides
    && (Harm.is_vehicle body || Harm.is_living body)
    && State.distance at (State.place body)
       <= Harm.width body ~from:at +. State.wide
  in
  List.fold_left
    (fun (t : State.t) ({ at; angle; by; left } as one : State.torpedo) ->
      let next = State.towards at ~angle ~far:(Float.min torpedo_speed left) in
      let bursts =
        left <= 0.
        || (not (Ground.afloat t.ground next))
        || List.exists (touches by next) (People.bindings t.bodies)
      in
      if bursts then Harm.blast t by at ~by:By_bomb ~radius:60. ~damage:100
      else
        let one = { one with at = next; left = left -. torpedo_speed } in
        { t with torpedoes = one :: t.torpedoes })
    { t with torpedoes = [] } t.torpedoes

(* The boat stops, and turns itself to what it aims at. *)
let aim_torpedo (t : State.t) n (body : State.body) (spot : Place.t) =
  let from = State.place body and ahead = Walk.angle body.man.walk in
  let off = Moves.off_by (State.facing from spot -. ahead) in
  if torpedoes_left body = 0 then
    State.change t n (fun body -> { body with aims = None })
  else if Float.abs off > 2. then
    let turn = Float.max (-3.) (Float.min 3. off) in
    State.change t n (fun body ->
        let walk = Walk.standing from ~angle:(ahead +. turn) in
        { body with bound = None; man = { body.man with walk } })
  else
    let t =
      State.change t n (fun body ->
          let left = torpedoes_left body - 1 in
          {
            body with
            aims = None;
            bound = None;
            rounds = (torpedo, left) :: List.remove_assoc torpedo body.rounds;
          })
    in
    let one =
      {
        State.at = from;
        angle = State.facing from spot;
        by = n;
        left = State.distance from spot;
      }
    in
    { t with torpedoes = one :: t.torpedoes }

(* {1 What turns and shoots} *)

let turns = 5.

(* As near, as far and as far round as it can. *)
let held_to (turret : Mission.turret) (drive : Mission.drive) ~from ~ahead at =
  let angle = State.facing from at and far = State.distance from at in
  let off = Moves.off_by (angle -. ahead) in
  let angle =
    match drive with
    | Fixed { turns } -> ahead +. Float.max (-.turns) (Float.min turns off)
    | Rowed | Driven _ | Tracked _ | Motorcycle | Launch | Submarine | Railed _
    | Cabin _ | Flown _ ->
        angle
  in
  let nearest =
    match turret.shot with Shell -> turret.nearest | Bullets _ | Torpedo -> 0.
  in
  let far = Float.max nearest (Float.min turret.farthest far) in
  { (State.towards from ~angle ~far) with z = (at : Place.t).z }

let shoot (t : State.t) n (turret : Mission.turret) ~from at =
  let ours = taken t n in
  let rest rests t =
    State.change t n (fun body -> { body with rest = rests })
  in
  match turret.shot with
  | Torpedo -> t
  | Shell -> rest turret.rests (shell t n ~from at)
  | Bullets { count; arc } ->
      let t = State.noise (State.cue t "AMETRALL" from) ~by:n from 500. in
      State.change
        (rest (turret.rests + count) t)
        n
        (fun body ->
          {
            (State.play "DISPARA" (float_of_int count) body) with
            burst =
              Some
                {
                  aim = at;
                  shots = count;
                  left = count;
                  arc;
                  every = 1;
                  damage = (if ours then 100 else 30);
                };
          })

(* It turns to what it aims at, and then shoots once. *)
let on (t : State.t) n (body : State.body) =
  match (turret body, body.aims) with
  | Some ({ shot = Torpedo; _ }, _), Some { spot; whom = _ } ->
      aim_torpedo t n body spot
  | Some ({ shot = Torpedo; _ }, _), None -> t
  | Some (turret, drive), Some { spot; whom } -> (
      let spot =
        match Option.bind whom (State.find t) with
        | Some target when State.acts target && State.outside target ->
            State.place target
        | Some _ | None -> spot
      in
      let from = State.place body and ahead = Walk.angle body.man.walk in
      let at = held_to turret drive ~from ~ahead spot in
      let off = Moves.off_by (State.facing from at -. body.gun) in
      let gun = body.gun +. Float.max (-.turns) (Float.min turns off) in
      let t = State.change t n (fun body -> { body with gun }) in
      let moves = Option.is_some body.bound || Option.is_some body.drives in
      let t =
        if turret.stops && moves then
          State.change t n (fun body -> { body with bound = None })
        else t
      in
      match body.burst with
      | None when Float.abs off <= turns && body.rest = 0 ->
          State.change (shoot t n turret ~from at) n (fun body ->
              { body with aims = None })
      | None | Some _ -> t)
  | Some (_, Fixed _), None | None, _ -> t
  | Some (_, _), None ->
      (* With nothing to shoot at it points ahead. *)
      State.change t n (fun body ->
          let off = Moves.off_by (Walk.angle body.man.walk -. body.gun) in
          let gun = body.gun +. Float.max (-.turns) (Float.min turns off) in
          { body with gun })

let aim (t : State.t) n ?whom spot =
  State.change t n (fun body -> { body with aims = Some { spot; whom } })

(* A boat that is its own gunner shoots at the nearest it sees. *)
let keep_watch (t : State.t) n (body : State.body) =
  match (body.man.job, body.man.watch) with
  | Some Crew, Some watch when not (taken t n) ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      let seen =
        People.fold
          (fun other (its : State.body) found ->
            let place = State.place its in
            let far = State.distance at place in
            if
              State.is_ours its && (not its.captive) && State.acts its
              && State.outside its
              && (not (State.disguised its))
              && (match its.cover with
                | Some { hidden; _ } -> not hidden
                | None -> true)
              && Watch.sees t.ground watch ~at ~body:facing
                   {
                     at = place;
                     lying = State.lying its;
                     stoops = State.stoops its;
                   }
              && Option.fold found ~none:true ~some:(fun (least, _, _) ->
                  far < least)
            then Some (far, other, place)
            else found)
          t.bodies None
      in
      let watch =
        Watch.look watch (Option.map (fun (_, _, place) -> place) seen)
      in
      let t =
        State.change t n (fun body ->
            { body with man = { body.man with watch = Some watch } })
      in
      Option.fold seen ~none:t ~some:(fun (_, whom, place) ->
          aim t n ~whom place)
  | ( ( Some
          ( Crew | Engineer _ | Keeper _ | Answers_telephone _ | Follows _
          | Listens _ )
      | None ),
      _ ) ->
      t
