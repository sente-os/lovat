module Place = Formats.Place
module People = State.People

let shouted (t : State.t) n at (shout : Mind.shout) =
  let cry ?(danger = false) sound radius =
    State.noise ~danger (State.cue t sound at) ~by:n at radius
  in
  match shout with
  | Halt -> cry "ALTO" 80.
  | Who_goes_there -> cry "QUIENVA" 150.
  | Body_found -> cry "VOZALARM" 150.
  | Alarm -> cry ~danger:true "VOZALARM" 300.

(* Whom he told to halt stands still, until the player has him do something, if
   the player wants it so. *)
let submit (t : State.t) (body : State.body) (shout : Mind.shout) =
  match (shout, Option.bind body.mind Mind.holds) with
  | Halt, Some whom when t.submits ->
      State.change t whom (fun man ->
          if Option.is_some man.rides || State.busy man then man
          else { (State.still man) with errand = None; legs = [] })
  | (Halt | Who_goes_there | Body_found | Alarm), (Some _ | None) -> t

let machine_gun_burst aim =
  { State.aim; shots = 8; left = 8; arc = 10.; every = 2; damage = 30 }

(* A nest's gun does not sweep: it shoots at where he will be when half the
   burst is gone. *)
let nest_burst (body : State.body) ~(at : Place.t) =
  let ahead = 7. in
  let on was is = is +. (ahead *. (is -. was)) in
  let aim = { at with x = on body.before.x at.x; y = on body.before.y at.y } in
  { State.aim; shots = 10; left = 10; arc = 0.; every = 1; damage = 30 }

(* The gun he stands at, where it is one that fires shells. *)
let cannon_of (t : State.t) (body : State.body) =
  People.fold
    (fun n (gun : State.body) found ->
      match (found, Guns.turret gun) with
      | Some _, _ -> found
      | None, Some ({ shot = Shell; _ }, Fixed _)
        when State.distance (State.place gun) (State.place body) < 2. ->
          Some n
      | None, (Some _ | None) -> None)
    t.bodies None

let fire (t : State.t) n ~at:target =
  match (State.find t n, State.find t target) with
  | Some ({ man = { role = Soldier { weapon; _ }; _ }; _ } as body), Some aimed
    -> (
      let from = State.place body and at = State.place aimed in
      let t = State.change t n (State.play "DISPARAR" 6.) in
      let t = State.change t target (fun body -> { body with wanted = true }) in
      let single sound radius =
        let t = State.noise (State.cue t sound from) ~by:n from radius in
        if Ground.clear t.ground ~from at then
          Harm.hit t target ~damage:30 Bullet
        else t
      in
      match weapon with
      | Rifle -> single "FUSIL" 400.
      | Pistol -> single "PISTOLA" 600.
      | Machine_gun ->
          let t = State.noise (State.cue t "METRALL0" from) ~by:n from 400. in
          State.change t n (fun body ->
              { body with burst = Some (machine_gun_burst at) })
      | Nest | Bunker _ -> (
          match cannon_of t body with
          | Some gun -> Guns.aim t gun ~whom:target at
          | None ->
              let t =
                State.noise (State.cue t "AMETRALL" from) ~by:n from 500.
              in
              State.change t n (fun body ->
                  { body with burst = Some (nest_burst aimed ~at) }))
      | Turret -> (
          match body.rides with
          | Some (vehicle, _) -> Guns.aim t vehicle ~whom:target at
          | None -> t)
      | Nothing -> t)
  | _, _ -> t

(* It is gone then, and its switch with it. *)
let shoot_decoy (t : State.t) n (body : State.body) at =
  let is (its : State.body) =
    State.is_decoy its && State.there its
    && State.distance (State.place its) at <= State.touching
  in
  if not (People.exists (fun _ its -> is its) t.bodies) then t
  else
    let from = State.place body in
    let t = State.change t n (State.play "DISPARAR" 6.) in
    let t = State.noise (State.cue t "FUSIL" from) ~by:n from 400. in
    let without out body = Kit.swap_things body ~out ~into:[] in
    {
      t with
      bodies =
        People.map
          (fun (its : State.body) ->
            if is its then { its with gone = true; sounds = false }
            else if State.is_ours its then
              without Kit.decoy_on (without Kit.decoy_off its)
            else its)
          t.bodies;
    }

let act n (t : State.t) (act : Mind.act) =
  match (act, State.find t n) with
  | _, None -> t
  (* In a vehicle he does nothing but shoot. *)
  | ( (Stop | Face _ | Run_to _ | Walk_to _ | Resume | Shout _ | Shoot_decoy _),
      Some { rides = Some _; _ } ) ->
      t
  | Stop, Some _ ->
      State.change t n (fun body ->
          let body = Errands.leave_round body in
          {
            (State.still body) with
            bound = None;
            man = { (State.still body).man with gait = Walking };
          })
  | Face angle, Some _ ->
      State.change t n (fun body ->
          State.standing (Errands.leave_round body) ~angle)
  | Run_to at, Some _ ->
      State.change t n (fun body ->
          Errands.gone_to t (Errands.leave_round body) 3. at ~gait:Running)
  | Walk_to at, Some _ ->
      State.change t n (fun body ->
          Errands.gone_to t (Errands.leave_round body) 2.5 at ~gait:Walking)
  | Resume, Some { round = Some round; _ } ->
      State.change t n (fun body ->
          Errands.gone_to t { body with bound = None } 1.5 (Walk.at round)
            ~gait:Walking)
  | Resume, Some { round = None; _ } -> t
  | Shout shout, Some body ->
      submit (shouted t n (State.place body) shout) body shout
  | Fire_at target, Some _ -> fire t n ~at:target
  | Shoot_decoy at, Some body -> shoot_decoy t n body at

let patrol (body : State.body) =
  match body.man.role with
  | Mission.Soldier { patrol; _ } -> patrol
  | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
  | Dog _ | Device _ | Wagon _ | Scenery ->
      None

let mates (body : State.body) other =
  match (patrol body, patrol other) with
  | Some one, Some another -> String.equal one another
  | _, _ -> false

let hidden (body : State.body) =
  match body.cover with Some { hidden; _ } -> hidden | None -> false

let seen_by (t : State.t) (body : State.body) =
  match body.man.watch with
  | None -> []
  | Some _ when Option.is_some body.listens -> []
  | Some watch ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      List.filter_map
        (fun (n, other) ->
          if
            State.is_ours other && (not other.captive) && State.acts other
            && State.outside other
            && (not (hidden other))
            && (not (State.disguised other))
            && Watch.sees t.ground watch ~at ~body:facing
                 {
                   at = State.place other;
                   lying = State.lying other;
                   stoops = State.stoops other;
                 }
          then
            Some
              {
                Mind.who = n;
                at = State.place other;
                moved = State.distance other.before (State.place other);
                wanted = other.wanted || Option.is_some other.rides;
              }
          else None)
        (People.bindings t.bodies)

let dead_seen (t : State.t) (body : State.body) mind =
  match (body.man.watch, Mind.calm mind) with
  | Some watch, true ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      People.fold
        (fun _ other found ->
          match found with
          | Some _ -> found
          | None ->
              if
                State.is_soldier other && other.dead && State.there other
                && Watch.sees t.ground watch ~at ~body:facing
                     { at = State.place other; lying = true; stoops = false }
              then Some (State.place other)
              else None)
        t.bodies None
  | Some _, false | None, _ -> None

(* The newest one he sees, where it is newer than all he has seen of that man. *)
let track_seen (t : State.t) (body : State.body) =
  match body.man.watch with
  | None -> None
  | Some watch ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      List.find_opt
        (fun (track : State.track) ->
          let seen =
            Option.value ~default:(-1)
              (List.find_map
                 (fun (whose, left_at) ->
                   if Int.equal whose track.whose then Some left_at else None)
                 body.noticed)
          in
          track.left_at > seen
          && Watch.sees t.ground watch ~at ~body:facing
               { at = track.spot; lying = true; stoops = false })
        t.tracks

let heard noises n at =
  let reaches (noise : State.noise) =
    noise.by <> n && State.distance noise.place at <= noise.radius
  in
  let nearest (a : State.noise) (b : State.noise) =
    Float.compare (State.distance a.place at) (State.distance b.place at)
  in
  match List.sort nearest (List.filter reaches noises) with
  | noise :: _ -> Some noise
  | [] -> None

(* What one of a patrol sees, its others know. *)
let shared sights (t : State.t) (body : State.body) own =
  match patrol body with
  | None -> own
  | Some _ ->
      let known = List.map (fun (seen : Mind.seen) -> seen.who) own in
      let others =
        People.fold
          (fun n other all ->
            if mates body other && State.acts other then
              Option.value (People.find_opt n sights) ~default:[] @ all
            else all)
          t.bodies []
      in
      own
      @ List.sort_uniq
          (fun (a : Mind.seen) (b : Mind.seen) -> Int.compare a.who b.who)
          (List.filter
             (fun (seen : Mind.seen) ->
               not (List.exists (Int.equal seen.who) known))
             others)

let all_calm (t : State.t) (body : State.body) =
  People.for_all
    (fun _ other ->
      (not (mates body other))
      || (not (State.acts other))
      || Option.fold other.mind ~none:true ~some:Mind.calm)
    t.bodies

(* Where he waits for the door of the house he saw one go into. *)
let at_door (t : State.t) (body : State.body) house =
  match State.find t house with
  | Some its ->
      State.there its
      && State.distance (State.place body) (State.place its) <= 30.
  | None -> false

let think noises sights (t : State.t) n =
  let own = Option.value (People.find_opt n sights) ~default:[] in
  match State.find t n with
  | Some { indoors = Some _; _ } -> t
  | Some ({ listens = Some (whom, left); hurt = false; _ } as body)
    when State.acts body && Option.is_none (heard noises n (State.place body))
    ->
      State.change t n (fun body ->
          let body = Errands.leave_round body in
          let angle =
            Option.fold (State.find t whom) ~none:(Walk.angle body.man.walk)
              ~some:(fun whom ->
                State.facing (State.place body) (State.place whom))
          in
          let listens = if left > 1 then Some (whom, left - 1) else None in
          { (State.standing body ~angle) with listens; bound = None })
  | Some { follows = Some house; hurt = false; _ } as found
    when List.is_empty own
         && Option.fold found ~none:false ~some:(fun body ->
             at_door t body house) ->
      State.change t n (fun body ->
          if Walk.moving body.man.walk then State.still body else body)
  | Some ({ mind = Some mind; _ } as body) when State.acts body ->
      let seen = shared sights t body own in
      let at = State.place body in
      let heard = heard noises n at in
      let track = track_seen t body in
      let senses =
        {
          Mind.at;
          seen;
          heard = Option.map (fun (noise : State.noise) -> noise.place) heard;
          decoy =
            Option.fold heard ~none:false ~some:(fun (noise : State.noise) ->
                noise.decoy);
          body = dead_seen t body mind;
          print =
            Option.map
              (fun (track : State.track) -> (track.spot, track.points))
              track;
          hurt = body.hurt;
          way =
            (if body.blocked then `Blocked
             else if Walk.moving body.man.walk then `Going
             else `There);
        }
      in
      let random = Hashtbl.hash (n, t.clock) in
      let mind, does = Mind.tick ~random senses mind in
      let looked =
        Option.map
          (fun watch ->
            Watch.look watch
              (match own with
              | (first : Mind.seen) :: _ -> Some first.at
              | [] -> None))
          body.man.watch
      in
      let t =
        State.change t n (fun body ->
            {
              body with
              mind = Some mind;
              listens = None;
              hurt = false;
              noticed =
                (match track with
                | Some { whose; left_at; _ } ->
                    (whose, left_at) :: List.remove_assoc whose body.noticed
                | None -> body.noticed);
              (* Whom he sees draws him more than where one went. *)
              follows =
                (if List.is_empty own && not (Mind.calm mind) then body.follows
                 else None);
              man = { body.man with watch = looked };
            })
      in
      List.fold_left (act n) t does
  | Some _ | None -> t

(* One whose job has taken him from his round goes back when it is done. *)
let off_on_a_job (body : State.body) =
  match body.man.job with
  | Some (Engineer _ | Keeper _ | Answers_telephone _) -> body.temper > 0
  | Some (Follows _ | Listens _ | Crew) | None -> false

(* Back on his round, once all of his patrol are. *)
let resume (t : State.t) n (body : State.body) =
  match (body.round, body.mind) with
  | Some round, Some mind
    when Mind.calm mind
         && Option.is_none body.listens
         && (not (off_on_a_job body))
         && all_calm t body ->
      State.change t n (fun body ->
          {
            body with
            round = None;
            bound = None;
            blocked = false;
            man = { body.man with walk = round; gait = Walking };
          })
  | _, _ -> t
