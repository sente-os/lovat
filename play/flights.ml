module Place = Formats.Place

(* Every number is the original's: docs/rules.md. Both fly along the map, to
   smaller x. *)

let straight_up (at : Place.t) ~gone =
  if gone < 25 then { at with z = at.z +. 3. }
  else if gone < 175 then { at with x = at.x -. 5. }
  else if gone < 200 then { at with x = at.x -. 5.; z = at.z +. 7. }
  else at

let after (flight : Mission.flight) (at : Place.t) ~gone =
  match flight with
  | Straight_up -> straight_up at ~gone
  | Along { run; fast; climb; highest; no_further } ->
      let part = float_of_int (gone + 1) /. float_of_int (Int.max 1 run) in
      let x = at.x -. (fast *. Float.min 1. part) in
      let rises = climb *. float_of_int (Int.max 0 (gone + 1 - run)) in
      {
        at with
        x = (if x < no_further then at.x else x);
        z = Float.max at.z (Float.min highest (at.z +. rises));
      }

let on (t : State.t) n (body : State.body) =
  match (body.man.role, t.leaving, t.mission.escape) with
  | Vehicle { drive = Flown flight; _ }, Some _, Some { vehicle; _ }
    when String.equal vehicle body.man.name ->
      State.change t n (fun body ->
          let next = after flight (State.place body) ~gone:body.moves in
          let angle = Walk.angle body.man.walk in
          {
            body with
            moves = body.moves + 1;
            man = { body.man with walk = Walk.standing next ~angle };
          })
  | ( ( Vehicle _ | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy
      | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
      _,
      _ ) ->
      t
