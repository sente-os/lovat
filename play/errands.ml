module Place = Formats.Place
module People = State.People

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
            | Board -> State.there target && State.acts target
            | Enter -> State.there target
          in
          let reached =
            match (errand, target.man.role) with
            | (Board | Lift), Vehicle vehicle ->
                let angle = Walk.angle target.man.walk in
                State.off_side vehicle ~at ~angle from <= State.wide +. 2.
            | Enter, _ -> State.distance from at <= State.touching
            | (Stab | Lift | Board | Heal), _ ->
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
                List.sort nearest
                  (List.filter_map
                     (fun n ->
                       let angle = 15. *. float_of_int n in
                       Ground.stands t.ground ~step:35.
                         (State.at_side vehicle ~at ~angle:its ~towards:angle))
                     (List.init 24 Fun.id))
            | Commando | Soldier _ | Barrel | Station _ | Decoy | Scenery ->
                [ at ]
          in
          let stopped body =
            let body = State.standing body ~angle:(State.facing from at) in
            { body with errand = None; man = Order.stand_up body.man }
          in
          match (wanted, errand) with
          | false, (Stab | Lift | Board | Heal | Enter) ->
              State.change t n (fun body ->
                  { (State.still body) with errand = None })
          (* He waits there until the door is open. *)
          | true, Enter when reached ->
              if Walk.moving body.man.walk then
                State.change t n (State.standing ~angle:(State.facing from at))
              else t
          | true, Board when reached -> Vehicles.board t n ~vehicle:whom
          | true, Stab when reached ->
              State.change (State.cue t "CUCHI" from) n (fun body ->
                  {
                    (State.play "SACACUCHILLO" 13. (stopped body)) with
                    blow = Some (6, whom);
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
          | true, (Stab | Lift | Board | Heal | Enter) ->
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
                | House _ | Decoy | Scenery ->
                    None)
        | Some ((Stab | Lift | Heal | Enter), _, _) | None -> None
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
        let stops =
          List.map (fun at -> { Walk.at; wait = 0.; angle = None }) way
        in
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
