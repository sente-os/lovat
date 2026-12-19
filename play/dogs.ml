module People = State.People

(* All in ticks, and distances as the original's: docs/rules.md. *)
let runs = 5.
let leaps = 7.
let leap_from = 85.
let bite = 25
let roused = 200
let furious = 600
let forgets = 10

let dog (body : State.body) =
  match body.man.role with
  | Mission.Dog { master; barks } -> Some (master, barks)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Thing _ | Device _ | Wagon _ | Scenery ->
      None

let nearest_seen (t : State.t) (body : State.body) =
  match body.man.watch with
  | None -> None
  | Some watch ->
      let at = State.place body and facing = Walk.angle body.man.walk in
      People.fold
        (fun n (its : State.body) found ->
          let place = State.place its in
          let far = State.distance at place in
          if
            State.is_ours its && (not its.captive) && State.acts its
            && State.outside its && Option.is_none its.rides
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
          then Some (far, n, its)
          else found)
        t.bodies None

let bark (t : State.t) n (body : State.body) =
  (* Between barks, 5 to 30 ticks. *)
  let every = 5 + (Hashtbl.hash (n, t.clock / 30) mod 14) in
  if t.clock mod every > 0 then t
  else
    let at = State.place body in
    State.noise ~danger:false (State.cue t "LADRIDO" at) ~by:n at 300.

let goes (t : State.t) n at ~speed =
  State.change t n (fun body ->
      let gait = if speed > 2.5 then Mission.Running else Walking in
      let wades = Ground.afloat t.ground (State.place body) in
      let speed = if wades then speed /. 2. else speed in
      let body = Errands.gone_to t body speed at ~gait in
      (* On the way to the same place it is the walk he had. *)
      let walk = Walk.at_speed speed body.man.walk in
      { body with man = { body.man with walk; gait } })

let bitten (t : State.t) n whom (prey : State.body) =
  let t = Harm.hit t whom ~damage:bite Bite in
  State.change t n (fun body ->
      let at = State.place body in
      let past =
        State.towards (State.place prey)
          ~angle:(State.facing at (State.place prey))
          ~far:leap_from
      in
      { (Errands.gone_to t body runs past ~gait:Running) with rest = 25 })

let heel (t : State.t) n (body : State.body) master =
  let its = Option.bind master (State.by_name t) in
  match its with
  | None -> t
  | Some (_, its) ->
      let at = State.place its in
      let far = State.distance at (State.place body) in
      let pace = if far > 100. then 4. else 2. in
      if far > 45. then goes t n at ~speed:pace
      else if Walk.moving body.man.walk && far < 35. then
        State.change t n (fun body -> { (State.still body) with bound = None })
      else t

let on noises (t : State.t) n (body : State.body) =
  match dog body with
  | None -> t
  | Some (master, only_barks) -> (
      let at = State.place body in
      let hears (noise : State.noise) =
        noise.danger && State.distance noise.place at <= noise.radius
      in
      let alarmed = body.hurt || List.exists hears noises in
      let lives =
        Option.fold
          (Option.bind master (State.by_name t))
          ~none:false
          ~some:(fun (_, its) -> State.acts its)
      in
      let seen = nearest_seen t body in
      let temper =
        let grown =
          match seen with
          | Some (_, _, prey) ->
              let moved = State.distance prey.before (State.place prey) in
              Float.to_int (2. *. moved *. moved)
          | None -> 0
        in
        if alarmed then furious
        else Int.max 0 (Int.min furious (body.temper + grown) - 1)
      in
      let t =
        State.change t n (fun body ->
            {
              body with
              temper;
              hurt = false;
              man =
                {
                  body.man with
                  watch =
                    Option.map
                      (fun watch ->
                        Watch.look watch
                          (Option.map
                             (fun (_, _, prey) -> State.place prey)
                             seen))
                      body.man.watch;
                };
            })
      in
      match seen with
      | Some (_, _, prey) when only_barks ->
          let angle = State.facing at (State.place prey) in
          bark (State.change t n (State.standing ~angle)) n body
      | Some (_, _, prey) when lives && temper < roused ->
          (* Between his master and the one he sees. *)
          let t = bark t n body in
          let between =
            Option.map
              (fun (_, (its : State.body)) ->
                let from = State.place its in
                State.towards from
                  ~angle:(State.facing from (State.place prey))
                  ~far:100.)
              (Option.bind master (State.by_name t))
          in
          Option.fold between ~none:t ~some:(fun spot ->
              if State.distance at spot > 15. then goes t n spot ~speed:runs
              else
                let angle = State.facing at (State.place prey) in
                State.change t n (State.standing ~angle))
      | Some (far, whom, prey) ->
          let t =
            State.change (bark t n body) n (fun body ->
                { body with busy_for = forgets })
          in
          if body.rest > 0 then t
          else if far <= State.touching then bitten t n whom prey
          else
            goes t n (State.place prey)
              ~speed:(if far <= leap_from then leaps else runs)
      | None when body.busy_for > 0 ->
          State.change t n (fun body ->
              { body with busy_for = body.busy_for - 1 })
      | None when only_barks -> t
      | None -> heel t n body master)
