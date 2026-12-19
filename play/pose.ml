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
  let machine () =
    match person.one.role with
    | Mission.Device { does; _ } ->
        Option.bind (Animation.first animation) (fun sequence ->
            let frames = Animation.frames sequence in
            let last = Int.min (frames - 1) in
            let part =
              float_of_int person.worked
              /. float_of_int (Int.max 1 (Device.takes does))
            in
            match does with
            | Petrol _ ->
                (* A jet first, and then a pool that grows. *)
                if person.worked < 20 then None
                else
                  (* The last of its frames may show nothing. *)
                  let rec shown frame =
                    match Animation.picture sequence ~frame ~angle:0. with
                    | None when frame > 0 -> shown (frame - 1)
                    | Some _ | None -> frame
                  in
                  Some (sequence, shown (last ((person.worked - 20) / 8)))
            | Ladder _ | Barrier _ | Gate _ ->
                Some
                  ( sequence,
                    last (Float.to_int (part *. float_of_int (frames - 1))) )
            | Switch _ | Works _ -> Some (sequence, last person.worked)
            | Telephone _ | Crossing _ | Lock _ | Bridge _ | Hollow _ | Mine
            | Fence _ | Relay _ | Cell _ | Panel ->
                Some (sequence, 0))
    | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
    | Thing _ | Dog _ | Wagon _ | Scenery ->
        None
  in
  let is_machine =
    match person.one.role with
    | Mission.Device _ -> true
    | Commando | Soldier _ | Barrel | Station _ | Vehicle _ | House _ | Decoy
    | Thing _ | Dog _ | Wagon _ | Scenery ->
        false
  in
  if is_machine then machine ()
  else
    match (move, person.alive) with
    | Some (move, sequence), false when move.since >= Animation.ticks sequence
      ->
        Some
          (match Animation.find animation "TUMBA" with
          | Some lying -> (lying, 0)
          | None -> in_time sequence move)
    | Some (move, sequence), (true | false) -> Some (in_time sequence move)
    | None, (true | false) -> on_the_way ()
