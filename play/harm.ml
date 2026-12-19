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
  | Burnt
  | Electric
  | Bite

(* The vehicle whose roof is over him. *)
let shelter (t : State.t) (body : State.body) =
  Option.bind body.rides (fun (number, _) ->
      match State.find t number with
      | Some { man = { role = Vehicle { covered = true; _ }; _ }; _ } ->
          Some number
      | Some _ | None -> None)

(* Once the mission is won, nothing hurts them on their way off the map. *)
let spared (t : State.t) (body : State.body) =
  Option.is_some t.leaving
  && (State.is_ours body
     || Option.fold t.mission.escape ~none:false
          ~some:(fun (escape : Mission.escape) ->
            String.equal escape.vehicle body.man.name))

(* Petrol, as it runs, is lit by all that a barrel is, and by a spark. *)
let lights = function
  | Bullet | Blast _ | Burnt | Electric -> true
  | Blade | Poison | Harpoon | Trapped | Crushed | Bite -> false

let set_off body = { body with State.fuse = true }

(* A dinghy nobody alive is in. *)
let puncture (t : State.t) n =
  match State.find t n with
  | Some
      ({
         man = { role = Vehicle { drive = Rowed; explodes = None; _ }; _ };
         dead = false;
         _;
       } :
        State.body)
    when not
           (People.exists
              (fun _ (body : State.body) ->
                Option.fold body.rides ~none:false ~some:(fun (its, _) ->
                    Int.equal its n)
                && State.acts body)
              t.bodies) ->
      State.change t n (fun body ->
          {
            (State.play "PINCHAR" Float.infinity body) with
            dead = true;
            bound = None;
            burns = Some 0;
          })
  | Some _ | None -> t

let rec hit ?(indoors = false) (t : State.t) n ~damage harm =
  match State.find t n with
  | Some body when spared t body -> t
  (* What would hit him hits what he is in. *)
  | Some body when (not indoors) && Option.is_some (shelter t body) ->
      Option.fold (shelter t body) ~none:t ~some:(fun number ->
          hit t number ~damage harm)
  | Some body
    when (State.outside body || (State.there body && indoors)) && not body.dead
    -> (
      match body.man.role with
      | Vehicle { explodes = None; _ } -> puncture t n
      | House _ | Decoy | Wagon _ | Scenery -> t
      | Device { does = Relay { to_; _ }; _ } ->
          Option.fold (State.by_name t to_) ~none:t ~some:(fun (n, _) ->
              hit t n ~damage harm)
      | Device { does = Petrol _; _ } ->
          if body.on && lights harm && Option.is_none body.burns then
            State.change t n set_off
          else t
      | Device { does = Mine; _ } -> State.change t n set_off
      | Device { explodes = Some { shots; falls_to; _ }; _ } ->
          wear t n ~shots ~falls_to harm
      | Device { explodes = None; _ } -> t
      | Thing (Trap | Uniform | Box _) -> t
      | Thing (Bomb _) -> (
          match harm with
          | Blade | Poison | Trapped -> t
          | Bullet | Harpoon | Blast _ | Crushed | Burnt | Electric | Bite ->
              State.change t n set_off)
      | Vehicle { explodes = Some { shots; falls_to; _ }; _ } ->
          wear t n ~shots ~falls_to harm
      | Station { falls_to; relays; _ } -> (
          match (harm, body.burns) with
          | Blast blast, None when List.mem blast falls_to ->
              let t =
                State.change t n (fun body ->
                    { body with fuse = true; burns = Some 0 })
              in
              Option.fold
                (Option.bind relays (State.by_name t))
                ~none:t
                ~some:(fun (n, _) -> hit t n ~damage harm)
          | ( ( Blast _ | Bullet | Blade | Poison | Harpoon | Trapped | Crushed
              | Burnt | Electric | Bite ),
              _ ) ->
              t)
      | Barrel -> (
          match harm with
          | Bullet | Blast _ | Burnt | Electric -> State.change t n set_off
          | Blade | Poison | Harpoon | Trapped | Crushed | Bite -> t)
      (* It goes with its building, and not before. *)
      | Soldier { weapon = Bunker _; _ } -> t
      | Commando | Soldier _ | Dog _ ->
          let at = State.place body in
          let t = State.drop t n in
          let left = body.life - damage in
          let ours = State.is_ours body in
          let t =
            if ours then { t with harmed = t.harmed + Int.min damage body.life }
            else t
          in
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
            let left_empty t =
              Option.fold body.rides ~none:t ~some:(fun (its, _) ->
                  puncture t its)
            in
            State.cue
              (left_empty
              @@ State.change (say t Voice.Dies) n (fun body ->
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
              | Bullet | Harpoon | Trapped | Blast _ | Crushed | Burnt
              | Electric | Bite ->
                  "MUERTE")
              at)
  | Some _ | None -> t

(* One that takes so many shots, or one blast of those kinds. *)
and wear (t : State.t) n ~shots ~falls_to harm =
  match (harm, shots) with
  | Blast blast, _ ->
      if List.mem blast falls_to then State.change t n set_off else t
  | Crushed, _ -> State.change t n set_off
  | Bullet, Some _ ->
      State.change t n (fun body ->
          let life = Int.max 0 (body.life - 1) in
          { body with life; fuse = life = 0 })
  | Bullet, None
  | (Blade | Poison | Harpoon | Trapped | Burnt | Electric | Bite), _ ->
      t

let tall (body : State.body) =
  match body.man.role with
  | Mission.Barrel -> 20.
  | (Commando | Soldier _) when body.dead || State.lying body -> 5.
  | Commando when State.stoops body -> 20.
  | Thing _ -> 5.
  | Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy | Dog _
  | Device _ | Wagon _ | Scenery ->
      40.

(* The nearest to a place of what a building covers, and how far that is. *)
let nearest_wall rings ~at (from : Formats.Place.t) =
  let x = from.x -. (at : Formats.Place.t).x and y = from.y -. at.y in
  let nearer found (spot_x, spot_y) =
    let far = Float.hypot (x -. spot_x) (y -. spot_y) in
    match found with
    | Some (least, _) when least <= far -> found
    | Some _ | None -> Some (far, (spot_x, spot_y))
  in
  let on_side (ax, ay) (bx, by) =
    let dx = bx -. ax and dy = by -. ay in
    let long = (dx *. dx) +. (dy *. dy) in
    let part =
      if long > 0. then (((x -. ax) *. dx) +. ((y -. ay) *. dy)) /. long else 0.
    in
    let part = Float.max 0. (Float.min 1. part) in
    (ax +. (part *. dx), ay +. (part *. dy))
  in
  let round found corners =
    match corners with
    | [] -> found
    | first :: rest ->
        fst
          (List.fold_left
             (fun (found, last) corner ->
               (nearer found (on_side last corner), corner))
             (found, first) (rest @ [ first ]))
  in
  Option.map
    (fun (far, (spot_x, spot_y)) ->
      (far, { at with Formats.Place.x = at.x +. spot_x; y = at.y +. spot_y }))
    (List.fold_left round None rings)

(* From its middle to the side that looks at a place. *)
let width (body : State.body) ~from =
  match body.man.role with
  | Mission.Vehicle vehicle ->
      let at = State.place body in
      let angle = Walk.angle body.man.walk in
      State.distance at from
      -. Float.max 0. (State.off_side vehicle ~at ~angle from)
  | Station { shape = Ring radius; _ } -> radius
  | Station { shape = Walls rings; _ } ->
      let at = State.place body in
      Option.fold (nearest_wall rings ~at from) ~none:State.wide
        ~some:(fun (far, _) -> State.distance at from -. far)
  | Commando | Soldier _ | Barrel | House _ | Decoy | Thing _ | Dog _ | Device _
  | Wagon _ | Scenery ->
      State.wide

(* From a blast, which begins 40 up, to the top of one's nearest side. *)
let reached (t : State.t) at (body : State.body) =
  let goal = State.place body in
  let far = State.distance at goal in
  let wide = width body ~from:at in
  let goal =
    match body.man.role with
    | Mission.Station { shape = Walls rings; _ } ->
        Option.fold (nearest_wall rings ~at:goal at) ~none:goal ~some:snd
    | Station { shape = Ring _; _ }
    | Commando | Soldier _ | Barrel | Vehicle _ | House _ | Decoy | Thing _
    | Dog _ | Device _ | Wagon _ | Scenery ->
        if far <= wide then at
        else State.towards goal ~angle:(State.facing goal at) ~far:wide
  in
  Ground.reached t.ground
    ~from:{ at with z = at.z +. 40. }
    { goal with z = (State.place body).z +. tall body }

let hollow (body : State.body) =
  match body.man.role with
  | Device { does = Hollow _; _ } -> not body.on
  | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _
  | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
      false

(* Of the ground that a blast can break, only the nearest to it does. *)
let break_ground (t : State.t) at ~radius =
  let nearest =
    People.fold
      (fun n body found ->
        let far = State.distance at (State.place body) in
        match found with
        | _ when (not (hollow body)) || far > radius -> found
        | Some (least, _, _) when least <= far -> found
        | Some _ | None -> Some (far, n, body))
      t.bodies None
  in
  match nearest with
  | None -> t
  | Some (_, n, body) ->
      let t = State.change t n (fun body -> { body with on = true }) in
      let t = State.tell t (Blown body.man.name) in
      Option.fold
        (match body.man.role with
        | Device { does = Hollow { sends; _ }; _ } -> sends
        | Device _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _
        | House _ | Decoy | Thing _ | Dog _ | Wagon _ | Scenery ->
            None)
        ~none:t ~some:(State.send t)

(* Whatever stands in a blast, unless the ground shelters it. *)
let blast (t : State.t) n at ~by ~radius ~damage =
  let t = State.noise ~blast:true (State.cue t "EXPLO1" at) ~by:n at 1200. in
  let t = { t with blasts = { at; since = 0. } :: t.blasts } in
  if damage <= 0 then t
  else
    People.fold
      (fun other body t ->
        if
          other <> n && State.outside body
          && State.distance at (State.place body)
             <= radius +. width body ~from:at
          && reached t at body
        then hit t other ~damage (Blast by)
        else t)
      t.bodies
      (break_ground t at ~radius)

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
      | Mission.Soldier { weapon = Bunker _; _ }
        when String.equal body.man.name building ->
          State.change t house (fun body -> { body with gone = true })
      | Mission.House { building = Some its; _ } when String.equal its building
        ->
          List.fold_left
            (fun t (n, _) ->
              hit t n ~indoors:true ~damage:20000 (Blast By_house))
            (State.change t house (fun body ->
                 { body with gone = true; reserve = 0 }))
            (within t house)
      | House _ | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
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

let crater (t : State.t) at =
  if Ground.afloat t.ground at then t else { t with craters = at :: t.craters }

let explode (t : State.t) n (body : State.body) =
  let at = State.place body in
  let t = State.change t n (fun body -> { body with fuse = false }) in
  let t = State.tell t (Blown body.man.name) in
  let vanish t = State.change t n (fun body -> { body with gone = true }) in
  match body.man.role with
  | Mission.Vehicle { explodes = Some { reach; harm; _ }; _ } ->
      blast (wreck t n) n at ~by:By_vehicle ~radius:reach ~damage:harm
  | Station { radius; damage; blast = by; sends; _ } ->
      (* One that the mission itself sets off burns as any other. *)
      let t =
        State.change t n (fun body ->
            { body with burns = Some (Option.value body.burns ~default:0) })
      in
      let t = Option.fold sends ~none:t ~some:(State.send t) in
      blast (bring_down t ~building:body.man.name) n at ~by ~radius ~damage
  | Device { does = Petrol { sends; _ }; _ } ->
      let t =
        State.change t n (fun body -> { body with burns = Some 0; on = false })
      in
      Option.fold sends ~none:t ~some:(State.send t)
  | Device { does = Mine; _ } ->
      blast (crater (vanish t) at) n at ~by:By_little ~radius:20. ~damage:200
  | Device { explodes = Some { reach; harm; _ }; does; _ } ->
      let t =
        match does with
        | Gate { part = Some (x, y); _ } ->
            {
              t with
              ground = Ground.opened t.ground { at with x; y } ~open_:true;
            }
        | Gate { part = None; _ }
        | Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _ | Lock _
        | Bridge _ | Petrol _ | Hollow _ | Mine | Fence _ | Ladder _ | Relay _
        | Cell _ | Panel ->
            t
      in
      blast
        (State.tell (vanish t) (Gone body.man.name))
        n at ~by:By_vehicle ~radius:reach ~damage:harm
  | Thing (Bomb _) ->
      blast (crater (vanish t) at) n at ~by:By_bomb ~radius:200. ~damage:250
  | Barrel | Commando | Soldier _
  | Vehicle { explodes = None; _ }
  | Device { explodes = None; _ }
  | Thing (Trap | Uniform | Box _)
  | House _ | Decoy | Dog _ | Wagon _ | Scenery ->
      blast (crater (vanish t) at) n at ~by:By_little ~radius:100. ~damage:20000

(* {1 The ground} *)

let in_part (t : State.t) at (body : State.body) =
  State.outside body && State.acts body
  && Ground.same_part t.ground at (State.place body)

let is_living (body : State.body) =
  match body.man.role with
  | Commando | Soldier _ | Dog _ -> true
  | Vehicle _ | Barrel | Station _ | House _ | Decoy | Thing _ | Device _
  | Wagon _ | Scenery ->
      false

let is_vehicle (body : State.body) =
  match body.man.role with
  | Mission.Vehicle _ -> true
  | Commando | Soldier _ | Dog _ | Barrel | Station _ | House _ | Decoy
  | Thing _ | Device _ | Wagon _ | Scenery ->
      false

let hit_there (t : State.t) (x, y) ~damage harm =
  match Ground.top_part t.ground ~x ~y with
  | None -> t
  | Some at ->
      People.fold
        (fun n body t ->
          if (is_living body || is_vehicle body) && in_part t at body then
            hit t n ~damage harm
          else t)
        t.bodies t

let open_part (t : State.t) (x, y) ~open_ =
  match Ground.top_part t.ground ~x ~y with
  | None -> t
  | Some at -> { t with ground = Ground.opened t.ground at ~open_ }

let spoil (t : State.t) part =
  open_part (hit_there t part ~damage:1000 (Blast By_bomb)) part ~open_:false

let occupied (t : State.t) (x, y) =
  match Ground.top_part t.ground ~x ~y with
  | None -> false
  | Some at ->
      People.exists
        (fun _ body -> (is_living body || is_vehicle body) && in_part t at body)
        t.bodies

(* {1 The player's men} *)

let refuse (t : State.t) n =
  match State.find t n with
  | Some body ->
      State.say (State.cue t "NODISP" (State.place body)) n Voice.Refuses
  | None -> t

(* He answers the first click of two alone. *)
let answer (t : State.t) n ~run line = if run then t else State.say t n line
