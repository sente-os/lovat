module People = State.People

(* Those who saw him go in, of the soldiers who leave their rounds. *)
let saw_enter sights (t : State.t) n ~house =
  let saw other =
    List.exists
      (fun (seen : Mind.seen) -> Int.equal seen.who n)
      (Option.value (People.find_opt other sights) ~default:[])
  in
  {
    t with
    bodies =
      People.mapi
        (fun other (body : State.body) ->
          match body.man.role with
          | Mission.Soldier { leaves = true; _ }
            when State.acts body && saw other ->
              { body with follows = Some house }
          | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _
          | Decoy | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
              body)
        t.bodies;
  }

(* Who is at the door to go in, and who to come out. *)
let at_the_door (t : State.t) house =
  let its (body : State.body) =
    match (body.indoors, body.errand) with
    | Some { house = where; out = Some out; _ }, _ when Int.equal where house ->
        Some (`Out out)
    | None, Some (Enter, where, _)
      when Int.equal where house && not (State.busy body) -> (
        match State.find t house with
        | Some door
          when State.distance (State.place body) (State.place door)
               <= State.touching ->
            Some `In
        | Some _ | None -> None)
    | None, _
      when Option.equal Int.equal body.follows (Some house)
           && Soldiers.at_door t body house ->
        Some `In
    | (Some _ | None), _ -> None
  in
  List.filter_map
    (fun (n, body) ->
      if State.acts body then Option.map (fun way -> (n, way)) (its body)
      else None)
    (People.bindings t.bodies)

(* Those who were told to go together do, as each has a spot of his own. *)
let rec let_out (t : State.t) house = function
  | [] -> t
  | (_, (first : State.order_out)) :: _ as all ->
      let together, others =
        List.partition
          (fun (_, (out : State.order_out)) -> Int.equal out.told first.told)
          all
      in
      let numbers = List.map fst together in
      let t =
        List.fold_left
          (fun t n -> Doors.come_outside t n house ~places:first.places)
          t numbers
      in
      let t =
        if List.is_empty first.places then t
        else Moves.walk t numbers ~run:first.run first.places
      in
      let_out t house others

(* It opens while somebody is at it, and once it is open they go through. It
   stays so for 5 ticks after the last of them. *)
let open_and_shut sights (t : State.t) number =
  match State.find t number with
  | Some ({ man = { role = House _; _ }; _ } as house) when State.there house
    -> (
      match at_the_door t number with
      | [] when house.unused >= 5 ->
          State.change t number (fun body ->
              { body with door = Int.max 0 (body.door - 1) })
      | [] ->
          State.change t number (fun body ->
              { body with unused = body.unused + 1 })
      | _ :: _ when house.door < Doors.door_open ->
          State.change t number (fun body ->
              { body with door = body.door + 1; unused = 0 })
      | waiting ->
          let t =
            State.change t number (fun body -> { body with unused = 0 })
          in
          let outs =
            List.filter_map
              (fun (n, way) ->
                match way with `Out out -> Some (n, out) | `In -> None)
              waiting
          in
          List.fold_left
            (fun t (n, way) ->
              match way with
              | `Out _ -> t
              | `In ->
                  Doors.go_in
                    (saw_enter sights t n ~house:number)
                    n ~house:number)
            (let_out t house outs) waiting)
  | Some _ | None -> t

(* How long a soldier looks for someone in there is not known. *)
let searches_for = 20

(* A soldier in a house shoots the player's men there, and comes out once there
   are none. *)
let indoors_on (t : State.t) _ (body : State.body) =
  match body.indoors with
  | None -> t
  | Some stay when State.is_soldier body ->
      let found =
        List.filter
          (fun (_, other) -> State.is_ours other)
          (Harm.within t stay.house)
      in
      if List.is_empty found then t
      else if t.clock mod 5 = 0 then
        List.fold_left
          (fun t (n, _) -> Harm.hit t n ~indoors:true ~damage:30 Bullet)
          (State.cue t "FUSIL" (State.place body))
          found
      else t
  | Some _ -> t

let stay_on (t : State.t) n (body : State.body) =
  match body.indoors with
  | None -> t
  | Some stay ->
      let alone =
        not
          (List.exists
             (fun (_, other) -> State.is_ours other)
             (Harm.within t stay.house))
      in
      let out =
        if
          State.is_soldier body && alone && Option.is_some body.round
          && stay.spent >= searches_for
        then Some { State.places = []; run = false; told = t.clock }
        else stay.out
      in
      State.change t n (fun body ->
          { body with indoors = Some { stay with spent = stay.spent + 1; out } })
