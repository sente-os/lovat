(* His flight, in mission 16: each event of his route asks whether what he
   comes to still stands. *)

let lasts_inside = 100

let stands (t : State.t) name =
  match State.by_name t name with
  | Some (_, its) -> State.acts its && Option.is_none its.burns
  | None -> false

let go (t : State.t) n (body : State.body) name =
  Option.fold (Calls.way_called body name) ~none:t ~some:(Calls.take t n)

let inside (t : State.t) n then_ =
  match State.by_name t "COMANDANCIA" with
  | None -> t
  | Some (house, its) ->
      let t =
        State.change t n (fun body ->
            {
              body with
              indoors = Some { house; spent = 0; out = None };
              round = None;
              man =
                {
                  body.man with
                  walk = Walk.standing (State.place its) ~angle:0.;
                };
            })
      in
      { t with later = (lasts_inside, then_) :: t.later }

let outside (t : State.t) n (x, y) name =
  match Ground.top_part t.ground ~x ~y with
  | None -> t
  | Some at -> (
      let t =
        State.change t n (fun body ->
            {
              body with
              indoors = None;
              before = at;
              man = { body.man with walk = Walk.standing at ~angle:0. };
            })
      in
      match State.find t n with Some body -> go t n body name | None -> t)

let alarmed = "the general"

let stop_tram (t : State.t) =
  Option.fold (State.by_name t "TRANVIA") ~none:t ~some:(fun (n, _) ->
      State.change t n (fun body -> { body with drives = None; pace = 0. }))

let hear (t : State.t) event =
  let has_fled = List.exists (String.equal alarmed) t.fired in
  match (event, State.by_name t "GENERAL") with
  | "PARA", _ when has_fled -> stop_tram t
  | _, Some (n, body) when State.acts body -> (
      let unless name other = if stands t name then t else go t n body other in
      match event with
      | "RALA" when not has_fled ->
          go { t with fired = alarmed :: t.fired } n body "CHUI"
      | "ENGE" when stands t "COMANDANCIA" -> inside t n "SALE"
      | "SALE" when Option.is_some body.indoors ->
          outside t n (1577., 1225.) "HGDE"
      | "VC2D" -> unless "COCHE" "BCKH"
      | "VC1D" -> unless "COCHE2" "C1C2"
      | "HVAC" ->
          if stands t "COMANDANCIA" then inside t n "HUDE"
          else go t n body "C2C1"
      | "HUDE" when Option.is_some body.indoors ->
          outside t n (1104., 1418.) "HUDE"
      | "HAC1" -> unless "COCHE2" "TTC1"
      | "HAC2" -> unless "COCHE" "TTC2"
      | _ -> t)
  | _, (Some _ | None) -> t
