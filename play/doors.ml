(* {2 In a house} *)

let door_open = 6
let room_for = 20

(* Where one stands to go in, and comes out: in the doorway, or beside it where
   nobody can stand in it. *)
let doorsteps (t : State.t) house =
  let at = State.place house in
  List.filter_map
    (fun spot -> Ground.stands t.ground spot ~step:35.)
    (at
    :: List.init 24 (fun n ->
        State.towards at ~angle:(15. *. float_of_int n) ~far:(2. *. State.wide))
    )

let order_out (t : State.t) numbers ~run places =
  List.fold_left
    (fun t n ->
      State.change t n (fun body ->
          match body.indoors with
          | Some stay when not (List.is_empty places) ->
              let out = Some { State.places; run; told = t.clock } in
              { body with indoors = Some { stay with out } }
          | Some _ | None -> body))
    t numbers

let go_in (t : State.t) n ~house =
  match State.find t house with
  | Some its when List.length (Harm.within t house) < room_for ->
      State.change t n (fun body ->
          let angle = State.facing (State.place body) (State.place its) in
          {
            body with
            man =
              {
                (Order.stand_up body.man) with
                walk = Walk.standing (State.place its) ~angle;
              };
            errand = None;
            legs = [];
            bound = None;
            indoors = Some { house; spent = 0; out = None };
          })
  | Some _ | None -> State.change t n (fun body -> { body with errand = None })

(* On the step from which he can get where he is to go. *)
let come_outside (t : State.t) n house ~places =
  let steps = doorsteps t house in
  let leads step =
    List.exists
      (fun goal -> Option.is_some (Ground.way t.ground ~from:step goal))
      places
  in
  let step =
    match (List.find_opt leads steps, steps) with
    | Some step, _ | None, step :: _ -> step
    | None, [] -> State.place house
  in
  State.change t n (fun body ->
      let angle = Walk.angle body.man.walk +. 180. in
      (* One whose route goes on from there goes on with it. *)
      let walk =
        if Walk.on_its_way body.man.walk then
          Walk.moved_to step ~angle body.man.walk
        else Walk.standing step ~angle
      in
      {
        body with
        man = { body.man with walk };
        before = step;
        indoors = None;
        follows = None;
      })
