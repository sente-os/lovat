module People = State.People

type cause =
  | On of string  (** an event *)
  | Blown of string
  | Gone of string
  | Boarded of string
  | Dead of string
  | Any_goal_gone
  | Every_goal_gone

type outcome =
  | After of int * string  (** ticks until that event *)
  | Sinks of string list
  | Sends of string
  | Spoils of Device.part
  | Opens of Device.part
  | Clears of Device.part  (** it can be looked through *)
  | Blows of string
  | Breaks of { point : string; fires : string list }
      (** the nearest of those fires burns there, unless one has *)
  | Loses of string
  | Lines of string * bool
  | Frees of string
  | Hides of string
  | Shows of string
  | Belt  (** its other way *)

type rule = { cause : cause; once : bool; does : outcome list }

let once cause does = { cause; once = true; does }
let each cause does = { cause; once = false; does }
let bridge = [ (1202., 1717.); (1468., 1926.); (1748., 2193.) ]
let charges = [ "BOQUETE_PUENTE"; "BOQUETE1_PUENTE"; "BOQUETE2_PUENTE" ]
let dam_fires = List.init 4 (fun n -> Printf.sprintf "FUEGOPRESA%d" (n + 1))

let sleepers =
  [
    (1344., 1176.);
    (1400., 1191.);
    (1453., 1215.);
    (1500., 1233.);
    (1550., 1250.);
    (1615., 1275.);
    (1663., 1289.);
    (1715., 1308.);
  ]

(* The volumes of the map that are the ship, and the water behind it, which has
   none under it. *)
let ship =
  [ "PROABISMARK"; "PROABISMARK2"; "CANON01"; "CANON02"; "WATERBISMARK" ]
  @ List.init 5 (fun n -> Printf.sprintf "CUBIER%02d" (n + 1))

(* What happens in one mission alone, which no script says: docs/rules.md. *)
let of_mission = function
  | 2 ->
      once (Blown "ARCO") [ Spoils (2110., 1081.) ]
      :: List.map
           (fun (tent, part) -> once (Blown tent) [ Clears part ])
           [
             ("LONA1", (2409., 385.));
             ("LONA2", (2528., 518.));
             ("LONA3", (2439., 1009.));
             ("LONA4", (2535., 919.));
           ]
  | 3 ->
      let lines = [ "TRP1"; "TRP2"; "TRP3" ] in
      let all on = List.map (fun line -> Lines (line, on)) lines in
      [ each (On "DEAL") (all false); each (On "ACAL") (all true) ]
      @ List.map (fun fire -> once (Gone fire) [ Sends "CAMA" ]) dam_fires
      @ List.init 5 (fun n ->
          let point = Printf.sprintf "PUNTOEXPLOPRESA%d" (n + 1) in
          once (Blown point) [ Breaks { point; fires = dam_fires } ])
  | 4 ->
      [
        once (On "FUGA") [ Frees "PILOTO" ];
        once (Blown "PUERTAALAMBRADA") [ Frees "PILOTO" ];
        once (Boarded "TANQUE_AL") [ Sends "TROB" ];
        once (Blown "TANQUE_2") [ Sends "EXPL" ];
        once (Blown "TANQUE_3") [ Sends "EXPL" ];
      ]
  | 5 ->
      (* One after another along the ship. In which order is a guess. *)
      let aboard =
        List.init 8 (fun n ->
            let event = Printf.sprintf "ship %d" n in
            ( After (15 + (12 * n), event),
              once (On event) [ Blows (Printf.sprintf "AGUJEROPROA%d" (n + 2)) ]
            ))
      in
      [
        once (On "START") [ Hides "LANCHAREAC2"; Hides "TANQUE" ];
        once (On "RALA") [ Shows "LANCHAREAC2"; Shows "TANQUE"; Sends "PBC1" ];
        once (Dead "GUARESCLUSA") [ Sends "PBC1" ];
        once (On "AGUB")
          (Blows "AGUJEROPROA" :: Sinks ship :: List.map fst aboard);
      ]
      @ List.map (fun (_, rule) -> rule) aboard
  | 7 -> [ once (Gone "EXPL_LEOP1") [ Sends "COME" ] ]
  | 8 ->
      [
        once Any_goal_gone [ Sends "COME" ];
        once (Blown "CASA03A") [ Spoils (682., 1323.) ];
      ]
  | 9 ->
      [
        once Any_goal_gone [ Sends "COME" ];
        once (Blown "TECHO") [ Spoils (1930., 1155.) ];
      ]
  | 10 ->
      List.mapi
        (fun n charge ->
          once (On (Printf.sprintf "INT%d" (n + 1))) [ Blows charge ])
        charges
      @ List.map2
          (fun charge part -> once (Blown charge) [ Spoils part; Loses "BOOM" ])
          charges bridge
  | 11 ->
      once Every_goal_gone [ Sends "COME" ]
      :: List.map2
           (fun charge part -> once (Blown charge) [ Spoils part ])
           charges bridge
  | 12 ->
      [
        once (On "START") [ Lines ("BURN", false) ];
        once (On "BURN") [ Lines ("BURN", true) ];
      ]
  | 15 ->
      [
        once (Blown "TUNEL") [ Spoils (1250., 600.) ];
        each (On "CRP2") [ Sends "RRU2" ];
      ]
  | 16 -> [ once (On "HUGE") [ Loses "HUGE" ] ]
  | 17 ->
      each (On "I1ON") [ Belt ] :: each (On "I1OF") [ Belt ]
      :: List.mapi
           (fun n part ->
             once (On (Printf.sprintf "PRT%d" (n + 1))) [ Spoils part ])
           sleepers
  | 20 ->
      [
        once (Gone "V2_A") [ Opens (2073., 1113.) ];
        once (Gone "V2_B") [ Opens (2091., 1481.) ];
      ]
  | _ -> []

let is_done (body : State.body) =
  body.dead || body.gone || Option.is_some body.burns
  ||
  match Machines.device body with
  | Some (Hollow _) -> body.on
  | Some
      ( Switch _ | Works _ | Telephone _ | Barrier _ | Crossing _ | Gate _
      | Lock _ | Bridge _ | Petrol _ | Mine | Fence _ | Ladder _ | Relay _
      | Cell _ | Panel )
  | None ->
      false

let has_gone (body : State.body) =
  match body.man.role with
  | Mission.Station _ | Device _ | House _ | Barrel | Thing _ ->
      body.gone || (is_done body && Option.is_none body.burns)
  | Vehicle _ | Soldier _ | Commando | Decoy | Dog _ | Wagon _ | Scenery ->
      is_done body

(* All of that name, as a patrol has one name; one that nobody has is never
   done. *)
let goal_is (t : State.t) is name =
  let its =
    List.filter
      (fun (_, (body : State.body)) -> String.equal body.man.name name)
      (People.bindings t.bodies)
  in
  (not (List.is_empty its)) && List.for_all (fun (_, body) -> is body) its

let hold (t : State.t) name ~carried =
  let number = Option.map fst (State.by_name t name) in
  {
    t with
    bodies =
      People.mapi
        (fun n (body : State.body) ->
          let in_it = Option.map fst body.rides in
          if
            Option.equal Int.equal number (Some n)
            || (Option.is_some in_it && Option.equal Int.equal number in_it)
          then { body with carried }
          else body)
        t.bodies;
  }

let finish_with (t : State.t) ?(after = 1) verdict =
  match (t.verdict, t.coming) with
  | None, None -> { t with coming = Some (after, verdict) }
  | Some _, _ | None, Some _ -> t

let break (t : State.t) ~point ~fires =
  let its = List.filter_map (State.by_name t) fires in
  let lit (_, (body : State.body)) = body.fuse || is_done body in
  match State.by_name t point with
  | None -> t
  | Some _ when List.exists lit its -> t
  | Some (_, point) -> (
      let at = State.place point in
      let far (_, body) = State.distance at (State.place body) in
      let nearer found one =
        match found with
        | Some other when far other <= far one -> found
        | Some _ | None -> Some one
      in
      match List.fold_left nearer None its with
      | None -> t
      | Some (n, _) ->
          State.change t n (fun fire ->
              let walk = fire.man.walk in
              let walk = Walk.moved_to at ~angle:(Walk.angle walk) walk in
              { fire with man = { fire.man with walk }; fuse = true }))

let apply (t : State.t) = function
  | Sends event -> State.send t event
  | Sinks parts -> { t with sinks = Some (parts, t.clock) }
  | After (ticks, event) -> { t with later = (ticks, event) :: t.later }
  | Spoils part -> Harm.spoil t part
  | Opens part -> Harm.open_part t part ~open_:true
  | Clears (x, y) ->
      Option.fold (Ground.top_part t.ground ~x ~y) ~none:t ~some:(fun at ->
          { t with ground = Ground.see_through t.ground at })
  | Blows name ->
      Option.fold (State.by_name t name) ~none:t ~some:(fun (n, its) ->
          if is_done its then t
          else State.change t n (fun its -> { its with fuse = true; on = true }))
  | Breaks { point; fires } -> break t ~point ~fires
  | Loses why -> finish_with t { outcome = Lost; why }
  | Lines (called, armed) ->
      {
        t with
        trips =
          List.map
            (fun (trip : State.trip) ->
              if String.equal trip.line.called called then { trip with armed }
              else trip)
            t.trips;
      }
  | Frees name -> Machines.free t (fun body -> String.equal body.man.name name)
  | Hides name -> hold t name ~carried:true
  | Shows name -> hold t name ~carried:false
  | Belt -> { t with belt_aim = (if t.belt_aim > 0. then -3. else 1.) }

let key n = Printf.sprintf "rule %d" n

let run (t : State.t) holds =
  let _, t =
    List.fold_left
      (fun (n, (t : State.t)) rule ->
        let spent = List.exists (String.equal (key n)) t.fired in
        if spent || not (holds t rule.cause) then (n + 1, t)
        else
          let t =
            if rule.once then { t with fired = key n :: t.fired } else t
          in
          (n + 1, List.fold_left apply t rule.does))
      (0, t)
      (of_mission t.mission.number)
  in
  t

let heard (t : State.t) (news : State.news) =
  run t (fun _ cause ->
      match (cause, news) with
      | On event, Event { name; to_ = _ } -> String.equal event name
      | Blown one, Blown other
      | Gone one, Gone other
      | Boarded one, Boarded other ->
          String.equal one other
      | ( ( On _ | Blown _ | Gone _ | Boarded _ | Dead _ | Any_goal_gone
          | Every_goal_gone ),
          _ ) ->
          false)

(* Those that hang on how things stand, and on nothing that happens. *)
let watch (t : State.t) =
  run t (fun t cause ->
      match cause with
      | Any_goal_gone -> List.exists (goal_is t has_gone) t.objectives
      | Every_goal_gone ->
          (not (List.is_empty t.objectives))
          && List.for_all (goal_is t has_gone) t.objectives
      | Dead name -> goal_is t is_done name
      | On _ | Blown _ | Gone _ | Boarded _ -> false)

(* {1 A mine's belt} *)

let belts =
  [
    ((2048., 1747.), (0.475, -0.563));
    ((2115., 1665.), (1., 0.));
    ((2196., 1720.), (0.622, 0.419));
  ]

let run_belt (t : State.t) =
  if t.mission.number <> 17 then t
  else
    let gap = t.belt_aim -. t.belt in
    let belt = t.belt +. Float.max (-0.05) (Float.min 0.05 gap) in
    let near ((x, y), _) =
      People.exists
        (fun _ (body : State.body) ->
          let at = State.place body in
          Harm.is_living body && Float.hypot (at.x -. x) (at.y -. y) < 200.)
        t.bodies
    in
    let carried (t : State.t) ((x, y), (across, down)) =
      match Ground.top_part t.ground ~x ~y with
      | None -> t
      | Some part ->
          People.fold
            (fun n (body : State.body) t ->
              let at = State.place body in
              if
                Harm.is_living body && State.outside body
                && Option.is_none body.rides
                && Ground.same_part t.State.ground part at
              then
                let to_ =
                  {
                    at with
                    x = at.x +. (belt *. across);
                    y = at.y +. (belt *. down);
                  }
                in
                match Ground.stands t.ground to_ ~step:35. with
                | None -> t
                | Some to_ ->
                    State.change t n (fun body ->
                        let walk = body.man.walk in
                        {
                          body with
                          man =
                            {
                              body.man with
                              walk =
                                Walk.moved_to to_ ~angle:(Walk.angle walk) walk;
                            };
                        })
              else t)
            t.bodies t
    in
    List.fold_left carried { t with belt } (List.filter near belts)
