module People = State.People

(* How one is hurt. What a barrel stands, by it. *)
type harm =
  | Bullet
  | Blade
  | Poison
  | Harpoon
  | Trapped
  | Blast of Mission.blast
  | Crushed

(* The vehicle whose roof is over him. *)
let shelter (t : State.t) (body : State.body) =
  Option.bind body.rides (fun (number, _) ->
      match State.find t number with
      | Some { man = { role = Vehicle { covered = true; _ }; _ }; _ } ->
          Some number
      | Some _ | None -> None)

let rec hit ?(indoors = false) (t : State.t) n ~damage harm =
  match State.find t n with
  (* What would hit him hits what he is in. *)
  | Some body when (not indoors) && Option.is_some (shelter t body) ->
      Option.fold (shelter t body) ~none:t ~some:(fun number ->
          hit t number ~damage harm)
  | Some body
    when (State.outside body || (State.there body && indoors)) && not body.dead
    -> (
      match body.man.role with
      | Vehicle { explodes = None; _ } ->
          let empty =
            not
              (People.exists
                 (fun _ (body : State.body) ->
                   match body.rides with
                   | Some (its, _) -> Int.equal its n && State.acts body
                   | None -> false)
                 t.bodies)
          in
          if empty then
            State.change t n (fun body ->
                {
                  (State.play "PINCHAR" Float.infinity body) with
                  dead = true;
                  bound = None;
                  burns = Some 0;
                })
          else t
      | House _ | Decoy | Scenery -> t
      | Thing (Trap | Uniform | Box _) -> t
      | Thing (Bomb _) -> (
          match harm with
          | Blade | Poison | Trapped -> t
          | Bullet | Harpoon | Blast _ | Crushed ->
              State.change t n (fun body -> { body with fuse = true }))
      | Vehicle { explodes = Some { shots; falls_to; _ }; _ } -> (
          match harm with
          | Blast blast ->
              if List.mem blast falls_to then
                State.change t n (fun body -> { body with fuse = true })
              else t
          | Crushed -> State.change t n (fun body -> { body with fuse = true })
          | Bullet when Option.is_none shots -> t
          | Bullet ->
              State.change t n (fun body ->
                  let life = Int.max 0 (body.life - 1) in
                  { body with life; fuse = life = 0 })
          | Blade | Poison | Harpoon | Trapped -> t)
      | Station { falls_to; _ } -> (
          match (harm, body.burns) with
          | Blast blast, None when List.mem blast falls_to ->
              State.change t n (fun body ->
                  { body with fuse = true; burns = Some 0 })
          | (Blast _ | Bullet | Blade | Poison | Harpoon | Trapped | Crushed), _
            ->
              t)
      | Barrel -> (
          match harm with
          | Bullet | Blast _ ->
              State.change t n (fun body -> { body with fuse = true })
          | Blade | Poison | Harpoon | Trapped | Crushed -> t)
      | Commando | Soldier _ ->
          let at = State.place body in
          let t = State.drop t n in
          let left = body.life - damage in
          let ours = State.is_ours body in
          let say t line = if ours then State.say t n line else t in
          if left > 0 then
            let cry t =
              if ours then say t Voice.Hurt else State.cue t "HERIDO" at
            in
            cry
              (State.change t n (fun body ->
                   let body =
                     if State.is_ours body then
                       {
                         (State.still body) with
                         errand = None;
                         legs = [];
                         cover =
                           (match body.cover with
                           | Some { under = `Snow; _ } | None -> None
                           | Some { under = `Water; _ } -> body.cover);
                       }
                     else body
                   in
                   let body = { body with life = left; hurt = true } in
                   if State.lying body then body
                   else State.play "HERIDO1" 5. body))
          else
            let fall =
              if (n + t.clock) mod 2 = 0 then "MUERTE1" else "MUERTE2"
            in
            State.cue
              (State.change (say t Voice.Dies) n (fun body ->
                   {
                     (State.play fall Float.infinity (State.still body)) with
                     life = 0;
                     dead = true;
                     mind = None;
                     round = None;
                     errand = None;
                     deed = None;
                     burst = None;
                     held = None;
                     cover = None;
                   }))
              (match harm with
              | Blade | Poison -> "MUERCUCH"
              | Bullet | Harpoon | Trapped | Blast _ | Crushed -> "MUERTE")
              at)
  | Some _ | None -> t

let tall (body : State.body) =
  match body.man.role with
  | Mission.Barrel -> 20.
  | (Commando | Soldier _) when body.dead || State.lying body -> 5.
  | Commando when State.stoops body -> 20.
  | Thing _ -> 5.
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Scenery ->
      40.

(* From its middle to the side that looks at a place. *)
let width (body : State.body) ~from =
  match body.man.role with
  | Mission.Vehicle vehicle ->
      let at = State.place body in
      let angle = Walk.angle body.man.walk in
      State.distance at from
      -. Float.max 0. (State.off_side vehicle ~at ~angle from)
  | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
  | Scenery ->
      State.wide

(* From a blast, which begins 40 up, to the top of one's nearest side. *)
let reached (t : State.t) at (body : State.body) =
  let goal = State.place body in
  let far = State.distance at goal in
  let wide = width body ~from:at in
  let goal =
    if far <= wide then at
    else State.towards goal ~angle:(State.facing goal at) ~far:wide
  in
  Ground.reached t.ground
    ~from:{ at with z = at.z +. 40. }
    { goal with z = (State.place body).z +. tall body }

(* Whatever stands in a blast, unless the ground shelters it. *)
let blast (t : State.t) n at ~by ~radius ~damage =
  let t = State.noise (State.cue t "EXPLO1" at) ~by:n at 1200. in
  let t = { t with blasts = { at; since = 0. } :: t.blasts } in
  People.fold
    (fun other body t ->
      if
        other <> n && State.outside body
        && State.distance at (State.place body) <= radius +. width body ~from:at
        && reached t at body
      then hit t other ~damage (Blast by)
      else t)
    t.bodies t

let within (t : State.t) house =
  List.filter_map
    (fun (n, (body : State.body)) ->
      match body.indoors with
      | Some stay when Int.equal stay.house house && State.acts body ->
          Some (n, body)
      | Some _ | None -> None)
    (People.bindings t.bodies)

(* A house goes with the building it is the door of, and with all in it. *)
let bring_down (t : State.t) ~building =
  People.fold
    (fun house (body : State.body) t ->
      match body.man.role with
      | Mission.House { building = Some its; _ } when String.equal its building
        ->
          List.fold_left
            (fun t (n, _) ->
              hit t n ~indoors:true ~damage:20000 (Blast By_house))
            (State.change t house (fun body -> { body with gone = true }))
            (within t house)
      | House _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | Decoy
      | Thing _ | Scenery ->
          t)
    t.bodies t

(* Everyone in it dies, and its wreck stays. *)
let wreck (t : State.t) n =
  let t =
    People.fold
      (fun rider (body : State.body) t ->
        match body.rides with
        | Some (its, _) when Int.equal its n && State.acts body ->
            hit t rider ~indoors:true ~damage:20000 (Blast By_vehicle)
        | Some _ | None -> t)
      t.bodies t
  in
  State.change t n (fun body ->
      { body with dead = true; bound = None; burns = Some 0 })

let explode (t : State.t) n (body : State.body) =
  let at = State.place body in
  let t = State.change t n (fun body -> { body with fuse = false }) in
  match body.man.role with
  | Mission.Vehicle { explodes = Some { reach; harm; _ }; _ } ->
      blast (wreck t n) n at ~by:By_vehicle ~radius:reach ~damage:harm
  | Station { radius; damage; _ } ->
      blast
        (bring_down t ~building:body.man.name)
        n at ~by:By_house ~radius ~damage
  | Barrel | Commando | Soldier _
  | Vehicle { explodes = None; _ }
  | House _ | Decoy | Thing _ | Scenery ->
      let t = State.change t n (fun body -> { body with gone = true }) in
      let t =
        if Ground.afloat t.ground at then t
        else { t with craters = at :: t.craters }
      in
      let is_bomb =
        match body.man.role with
        | Thing (Bomb _) -> true
        | Thing (Trap | Uniform | Box _)
        | Barrel | Commando | Soldier _ | Station _ | Vehicle _ | House _
        | Decoy | Scenery ->
            false
      in
      if is_bomb then blast t n at ~by:By_bomb ~radius:200. ~damage:250
      else blast t n at ~by:By_little ~radius:100. ~damage:20000

(* {1 The player's men} *)

let refuse (t : State.t) n =
  match State.find t n with
  | Some body ->
      State.say (State.cue t "NODISP" (State.place body)) n Voice.Refuses
  | None -> t

(* He answers the first click of two alone. *)
let answer (t : State.t) n ~run line = if run then t else State.say t n line
