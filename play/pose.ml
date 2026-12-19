module Animation = Formats.Animation

(* Frames pass at an even pace: round and round, or up to the last. *)
let in_time sequence (move : World.move) =
  let frames = Animation.frames sequence in
  let ticks = Animation.ticks sequence in
  let frame =
    if ticks <= 0. then 0
    else Float.to_int (move.since /. ticks *. float_of_int frames)
  in
  (sequence, if move.again then frame else Int.min frame (frames - 1))

let aiming = function
  | "IT_PISTOLA" -> Some "APUNTAPISTOLA"
  | "IT_MIRILLA" -> Some "APUNTARIFLE"
  | "IT_METRALLETA" -> Some "APUNTAMETRALLETA"
  | "IT_ARPON" -> Some "APUNTAARPON"
  | _ -> None

(* One at a nest's gun sits at it in pictures of his own. *)
let at_gun (person : World.person) =
  match person.one.role with
  | Mission.Soldier { weapon = Nest; _ } -> person.alive
  | Soldier _ | Commando | Barrel | Station _ | Vehicle _ | House _ | Decoy
  | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ->
      false

let of_person animation (person : World.person) =
  let first names = List.find_map (Animation.find animation) names in
  let walk = person.one.walk in
  let lies =
    match person.one.gait with
    | Mission.Crawling -> true
    | Walking | Running -> false
  in
  let steps =
    match (person.load, person.one.gait) with
    | Some Mission.Barrel, _ -> "LLEVABARRIL"
    | ( Some
          ( Commando | Soldier _ | Station _ | Vehicle _ | House _ | Decoy
          | Thing _ | Dog _ | Device _ | Wagon _ | Scenery ),
        _ ) ->
        "LLEVARMUERTO"
    | None, Walking -> "ANDAR"
    | None, Running -> "CORRE"
    | None, Crawling -> "ARRASTRARSE"
  in
  let wrecked =
    match person.one.role with
    | Vehicle _ -> not person.alive
    | Commando | Soldier _ | Barrel | Station _ | House _ | Decoy | Thing _
    | Dog _ | Device _ | Wagon _ | Scenery ->
        false
  in
  let still () =
    let first_of sequence = (sequence, 0) in
    let here =
      if wrecked then [ "EXPLOTADO" ]
      else if at_gun person then [ "CANONERO" ]
      else if person.aboard then [ "EMBARCADO" ]
      else if lies || Option.is_some person.load then [ steps ]
      else
        Option.to_list (Option.bind person.tool aiming)
        @ if Option.is_some person.aims_at then [ "APUNTAR" ] else []
    in
    match first (here @ [ "REPOSO" ]) with
    | Some sequence -> Some (first_of sequence)
    | None -> Option.map first_of (Animation.first animation)
  in
  let on_the_way () =
    match Animation.find animation steps with
    | Some sequence when Walk.moving walk && Animation.distance sequence > 0. ->
        let part = Walk.walked walk /. Animation.distance sequence in
        let frames = float_of_int (Animation.frames sequence) in
        Some (sequence, Float.to_int (part *. frames))
    | Some _ | None -> still ()
  in
  let move =
    Option.bind person.move (fun move ->
        Option.map
          (fun sequence -> (move, sequence))
          (let named = Animation.find animation in
           if at_gun person && String.equal move.name "DISPARAR" then
             named "CANONERODISPARAR"
           else named move.name))
  in
  match (move, person.alive) with
  | Some (move, sequence), false when move.since >= Animation.ticks sequence ->
      Some
        (match Animation.find animation "TUMBA" with
        | Some lying -> (lying, 0)
        | None -> in_time sequence move)
  | Some (move, sequence), (true | false) -> Some (in_time sequence move)
  | None, (true | false) -> on_the_way ()
