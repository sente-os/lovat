module Place = Formats.Place
module People = State.People

(* How long he goes on looking at one who has stopped talking to him. *)
let listens_for = 10

(* For as long as the player likes: the one he talks to, and all of his patrol,
   look at him and do nothing else. *)
let talk (t : State.t) n (body : State.body) ~whom ~from ~at =
  let t =
    if Walk.moving body.man.walk then
      State.change (State.cue t "SOLDAT" from) n (fun body ->
          {
            (State.standing body ~angle:(State.facing from at)) with
            man = (State.standing body ~angle:(State.facing from at)).man;
          })
    else State.change t n (State.standing ~angle:(State.facing from at))
  in
  let patrol (body : State.body) =
    match body.man.role with
    | Mission.Soldier { patrol; _ } -> patrol
    | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy | Thing _
    | Dog _ | Device _ | Wagon _ | Scenery ->
        None
  in
  let his = Option.bind (State.find t whom) patrol in
  let with_him number other =
    Int.equal number whom
    || (Option.is_some his && Option.equal String.equal (patrol other) his)
  in
  let calm (body : State.body) =
    Option.fold body.mind ~none:true ~some:Mind.calm
  in
  let all_calm =
    People.for_all
      (fun number other -> (not (with_him number other)) || calm other)
      t.bodies
  in
  if not all_calm then t
  else
    {
      t with
      bodies =
        People.mapi
          (fun number other ->
            if with_him number other then
              { other with listens = Some (n, listens_for) }
            else other)
          t.bodies;
    }

(* What was there for him. A box stays, open and empty. *)
let collected (t : State.t) n (target : State.body) ~from:number ~at =
  let t =
    State.change t n (fun body ->
        let body =
          State.standing body ~angle:(State.facing (State.place body) at)
        in
        { body with errand = None; man = Order.stand_up body.man })
  in
  let opened t =
    State.change t number (fun its ->
        { (State.play "ABIERTA" Float.infinity its) with set = false })
  in
  match target.man.role with
  | Mission.Thing Uniform ->
      State.change
        (State.change t number (fun its -> { its with gone = true }))
        n
        (fun body -> { body with uniform = Wanted })
  | Thing (Box (Rounds { weapon; count })) ->
      State.change (opened t) n (fun body -> Kit.gain body weapon count)
  | Thing (Box Bombs) ->
      let t = opened t in
      {
        t with
        bodies =
          People.map
            (fun (its : State.body) ->
              if Option.equal Int.equal its.packed_by (Some number) then
                { its with packed_by = Some n }
              else its)
            t.bodies;
      }
  | Thing (Bomb _ | Trap)
  | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Dog _ | Device _ | Wagon _ | Scenery ->
      t

(* A tick on the way to whom he is sent to, and what he does there. *)
let on_errand (t : State.t) n (body : State.body) =
  match body.errand with
  | None -> t
  | Some (errand, whom, run) -> (
      match State.find t whom with
      | None -> State.change t n (fun body -> { body with errand = None })
      | Some target -> (
          let from = State.place body and at = State.place target in
          let wanted =
            match errand with
            | Stab -> State.acts target
            | Lift ->
                Commands.can_lift body target || Commands.can_fold t n body whom
            | Heal -> Commands.wounded target
            | Board ->
                State.there target && State.acts target
                && not (Vehicles.hostile t whom)
            | Enter -> State.there target
            | Collect -> Commands.can_collect body target
            | Talk -> Commands.can_distract body target
            | Work -> Machines.can_work body target
          in
          let reached =
            match (errand, target.man.role) with
            | (Board | Lift), Vehicle vehicle ->
                let angle = Walk.angle target.man.walk in
                State.off_side vehicle ~at ~angle from <= State.wide +. 2.
                (* As far from a boat as one gets out of it. *)
                || Vehicles.on_water vehicle
                   && State.distance from at <= Vehicles.out_at vehicle +. 2.
            | Enter, _ -> State.distance from at <= State.touching
            | Talk, _ -> State.distance from at <= 40.
            | Work, _ -> Machines.within_reach body target
            | (Stab | Lift | Board | Heal | Collect), _ ->
                State.distance from at <= State.touching
                && Float.abs (from.z -. at.z) < 1.
          in
          (* He can't walk to the middle of one, nor on water. *)
          let nearest (a : Place.t) b =
            Float.compare (State.distance from a) (State.distance from b)
          in
          let goals =
            match target.man.role with
            | House _ -> List.sort nearest (Doors.doorsteps t target)
            | Vehicle vehicle ->
                let its = Walk.angle target.man.walk in
                let round side =
                  List.filter_map
                    (fun n ->
                      Ground.stands t.ground ~step:35.
                        (side (15. *. float_of_int n)))
                    (List.init 24 Fun.id)
                  |> List.sort nearest
                in
                let touching angle =
                  State.at_side vehicle ~at ~angle:its ~towards:angle
                in
                let far = Vehicles.out_at vehicle in
                round touching
                @
                if Vehicles.on_water vehicle then
                  round (fun angle -> State.towards at ~angle ~far)
                else []
            | Device _ -> List.sort nearest (Machines.places t target)
            | Commando | Soldier _ | Barrel | Station _ | Decoy | Thing _
            | Dog _ | Wagon _ | Scenery ->
                [ at ]
          in
          let stopped body =
            let body = State.standing body ~angle:(State.facing from at) in
            { body with errand = None; man = Order.stand_up body.man }
          in
          match (wanted, errand) with
          | false, (Stab | Lift | Board | Heal | Enter | Collect | Talk | Work)
            ->
              State.change t n (fun body ->
                  { (State.still body) with errand = None })
          (* He waits there until the door is open. *)
          | true, Enter when reached ->
              if Walk.moving body.man.walk then
                State.change t n (State.standing ~angle:(State.facing from at))
              else t
          | true, Board when reached -> Vehicles.board t n ~vehicle:whom
          | true, Work when reached ->
              Machines.work (State.change t n stopped) n ~on:whom
          | true, Talk when reached -> talk t n body ~whom ~from ~at
          | true, Collect when reached -> collected t n target ~from:whom ~at
          | true, Stab
            when reached
                 && Option.equal String.equal body.held (Some Kit.syringe) ->
              State.change t n (fun body ->
                  {
                    (State.play "JERINGA" 12. (stopped body)) with
                    deed = Some (10, Injects whom);
                  })
          | true, Stab when reached ->
              State.change (State.cue t "CUCHI" from) n (fun body ->
                  {
                    (State.play "SACACUCHILLO" 13. (stopped body)) with
                    deed = Some (6, Stabs whom);
                  })
          | true, Heal when reached ->
              Commands.heal (State.change t n stopped) n ~whom
          | true, Lift when reached && Commands.is_dinghy target ->
              if Option.is_some target.folds then t
              else
                let t =
                  State.change t n (fun body ->
                      State.play "LANZABARCA" 9.
                        { (stopped body) with held = None })
                in
                State.change t whom (fun its ->
                    { (State.play "INFLAR2" 20. its) with folds = Some (20, n) })
          | true, Lift when reached && Option.is_some (Kit.kind_of target) ->
              State.change t n (fun body ->
                  {
                    (State.play "PONEBOMBA" 14. (stopped body)) with
                    held = None;
                    deed = Some (14, Picks_up whom);
                  })
          | true, Lift when reached && State.is_decoy target ->
              let t =
                State.change t n (fun body ->
                    let body = { (stopped body) with held = None } in
                    let body =
                      Kit.swap_things body ~out:Kit.decoy_on ~into:[]
                    in
                    Kit.swap_things body ~out:Kit.decoy_off ~into:[ Kit.decoy ])
              in
              State.change t whom (fun body ->
                  { body with gone = true; sounds = false })
          | true, Lift when reached ->
              let t =
                State.change t n (fun body ->
                    let body = stopped body in
                    let body = { body with carries = Some whom } in
                    if State.is_barrel target then
                      State.play "COGEBARRIL" 3. body
                    else body)
              in
              State.change t whom (fun body -> { body with carried = true })
          | true, (Stab | Lift | Board | Heal | Enter | Collect | Talk | Work)
            ->
              (* The way again, whenever he has gone from where it ends. *)
              let stale =
                match body.bound with
                | Some bound ->
                    State.distance bound at > State.wide
                    || not (Walk.moving body.man.walk)
                | None -> true
              in
              if not stale then t
              else
                let man = Order.go t.ground ~run goals body.man in
                if Walk.moving man.walk then
                  State.change t n (fun body ->
                      { body with man; bound = Some at })
                else State.change t n (fun body -> { body with errand = None }))
      )

(* How fast one dives is not known: as he crawls. *)
let diving = 2.5

let dive_on (t : State.t) n (body : State.body) =
  match (body.cover, body.bound) with
  | Some { under = `Water; _ }, Some bound -> (
      let from = State.place body in
      let boat =
        match body.errand with
        | Some (Board, number, _) ->
            Option.bind (State.find t number) (fun boat ->
                match boat.man.role with
                | Vehicle vehicle
                  when State.off_side vehicle ~at:(State.place boat)
                         ~angle:(Walk.angle boat.man.walk) from
                       <= State.wide +. 2. ->
                    Some number
                | Vehicle _ | Commando | Soldier _ | Barrel | Station _
                | House _ | Decoy | Thing _ | Dog _ | Device _ | Wagon _
                | Scenery ->
                    None)
        | Some ((Stab | Lift | Heal | Enter | Collect | Talk | Work), _, _)
        | None ->
            None
      in
      match boat with
      | Some boat ->
          Vehicles.board
            (State.change t n (fun body ->
                 { body with cover = None; doing = None; bound = None }))
            n ~vehicle:boat
      | None ->
          let angle = State.facing from bound in
          let far = Float.min diving (State.distance from bound) in
          let next = State.towards from ~angle ~far in
          if far < 0.5 || not (Ground.afloat t.ground next) then
            State.change t n (fun body -> { body with bound = None })
          else
            State.change t n (fun body ->
                let walk = Walk.standing next ~angle in
                { body with man = { body.man with walk } }))
  | (Some _ | None), _ -> t

(* Hidden once he has had the time, and as soon as nobody sees him. *)
let hide_on sights (t : State.t) n (body : State.body) =
  match body.cover with
  | None -> t
  | Some ({ under; since; hidden } as cover) ->
      let needs = match under with `Snow -> 60 | `Water -> 40 in
      let seen =
        People.exists
          (fun _ men ->
            List.exists (fun (man : Mind.seen) -> Int.equal man.who n) men)
          sights
      in
      let since = since + 1 in
      State.change t n (fun body ->
          {
            body with
            cover =
              Some
                {
                  cover with
                  since;
                  hidden = hidden || (since >= needs && not seen);
                };
          })

(* {1 Soldiers} *)

let gone_to (t : State.t) (body : State.body) speed at ~gait =
  let close =
    match body.bound with
    | Some bound -> State.distance bound at < State.wide
    | None -> false
  in
  if close && Walk.moving body.man.walk then body
  else
    let from = State.place body in
    let angle = Walk.angle body.man.walk in
    match Ground.way t.ground ~from at with
    | None -> { (State.still body) with bound = Some at; blocked = true }
    | Some way ->
        let stops = List.map Walk.stop way in
        let walk = Walk.along stops Stay ~speed ~from ~angle in
        {
          body with
          man = { body.man with walk; gait };
          bound = Some at;
          blocked = false;
        }

let leave_round (body : State.body) =
  if Option.is_some body.round then body
  else { body with round = Some body.man.walk }

(* Into the knapsack, once it is flat. *)
let fold_up (t : State.t) n (its : State.body) =
  match its.folds with
  | None -> t
  | Some (left, by) when left > 1 ->
      State.change t n (fun its -> { its with folds = Some (left - 1, by) })
  | Some (_, by) ->
      State.change
        (State.change t n (fun its ->
             { its with folds = None; carried = true; packed_by = Some by }))
        by
        (fun body -> Kit.swap_things body ~out:Kit.dinghy ~into:[ Kit.dinghy ])
