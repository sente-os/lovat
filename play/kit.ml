module People = State.People

let pistol = "IT_PISTOLA"
let machine_gun = "IT_METRALLETA"
let harpoon = "IT_ARPON"
let knife = "IT_CUCHILLO"
let hand = "IT_MANO"

type gun = { range : float; draw : string; shot : string; after : int }

let gun tool =
  if String.equal tool pistol then
    Some
      {
        range = 300.;
        draw = "DESENFUNDAPISTOLA";
        shot = "DISPARAPISTOLA";
        after = 1;
      }
  else if String.equal tool machine_gun then
    Some
      {
        range = 400.;
        draw = "DESENFUNDAMETRALLETA";
        shot = "DISPARAMETRALLETA";
        after = 10;
      }
  else if String.equal tool harpoon then
    Some
      {
        range = 200.;
        draw = "DESENFUNDAARPON";
        shot = "DISPARAARPON";
        after = 60;
      }
  else None

(* How long he draws: four to six ticks, by the man. *)
let drawing = 5

let on_ours (t : State.t) n f =
  match State.ours t n with
  | Some _ -> State.say (State.change t n f) n Voice.Does
  | None -> t

let lie_down (t : State.t) n =
  on_ours t n (fun body ->
      if Option.is_some body.carries then body
      else { body with man = Order.lie_down body.man })

let stand_up (t : State.t) n =
  on_ours t n (fun body -> { body with man = Order.stand_up body.man })

let decoy = "IT_SEGNUELO"
let decoy_off = "IT_ACTSENUELOOFF"
let decoy_on = "IT_ACTSENUELOON"
let camouflage = "IT_CAMUFLARSE"
let diving_gear = "IT_TRAJEBUZO"
let dinghy = "IT_BALSA"
let photograph = "IT_CARA"
let first_aid = "IT_BOTIQUIN"
let has (body : State.body) thing = List.exists (String.equal thing) body.things

let swap_things (body : State.body) ~out ~into =
  let kept =
    List.filter (fun thing -> not (String.equal thing out)) body.things
  in
  { body with things = into @ kept }

let in_reach (t : State.t) (body : State.body) (gun : gun) (target : State.body)
    =
  let from = State.place body and at = State.place target in
  State.distance from at <= gun.range && Ground.clear t.ground ~from at

let aims (t : State.t) n ~at =
  match (State.ours t n, State.find t at) with
  | Some body, Some target ->
      Option.map
        (fun gun ->
          if
            State.there target && (not target.dead)
            && in_reach t body gun target
          then `Yes
          else `No)
        (Option.bind body.held gun)
  | _, _ -> None

(* Five bullets, to both sides of him and at him: what stands where one comes
   down is hit, but none of the player's men. *)
let spray (t : State.t) (body : State.body) (target : State.body) =
  let from = State.place body and at = State.place target in
  let far = State.distance from at and ahead = State.facing from at in
  List.fold_left
    (fun (t : State.t) side ->
      let lands = State.towards from ~angle:(ahead +. side) ~far in
      People.fold
        (fun n other (t : State.t) ->
          if
            State.there other && (not other.dead)
            && (not (State.is_ours other))
            && State.distance lands (State.place other) <= State.wide
            && Ground.clear t.ground ~from (State.place other)
          then Harm.hit t n ~damage:100 Bullet
          else t)
        t.bodies t)
    t [ -10.; -5.; 0.; 5.; 10. ]

let shoot (t : State.t) n (body : State.body) tool (gun : gun) target_number
    (target : State.body) =
  if body.rest > 0 || not (in_reach t body gun target) then Harm.refuse t n
  else if String.equal tool machine_gun && body.rounds < 5 then Harm.refuse t n
  else
    let from = State.place body in
    let t =
      State.change t n (fun body ->
          let body =
            State.standing body ~angle:(State.facing from (State.place target))
          in
          let body = State.play gun.shot 4. body in
          {
            body with
            rest = gun.after;
            errand = None;
            rounds =
              (if String.equal tool machine_gun then body.rounds - 5
               else body.rounds);
          })
    in
    if String.equal tool machine_gun then
      spray
        (State.noise (State.cue t "METRALL0" from) ~by:n from 400.)
        body target
    else if String.equal tool harpoon then
      Harm.hit t target_number ~damage:100 Harpoon
    else
      Harm.hit
        (State.noise (State.cue t "PISTOLA" from) ~by:n from 600.)
        target_number ~damage:40 Bullet
