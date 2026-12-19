module Place = Formats.Place

type temper =
  | Nervous of int
  | Patient of { moves : int; approaches : bool }
  | At_sight of { settles : int }

type seen = { who : int; at : Place.t; moved : float; wanted : bool }

type senses = {
  at : Place.t;
  seen : seen list;
  heard : Place.t option;
  decoy : bool;
  body : Place.t option;
  print : (Place.t * float) option;
  hurt : bool;
  way : [ `Going | `There | `Blocked ];
}

type shout = Halt | Who_goes_there | Body_found | Alarm

type act =
  | Stop
  | Face of float
  | Run_to of Place.t
  | Walk_to of Place.t
  | Resume
  | Shout of shout
  | Fire_at of int
  | Shoot_decoy of Place.t

(* What drew him: a weaker thing never takes him from a stronger. *)
type lure = Print | Body | Sound | Decoy | Enemy

type phase =
  | On_round
  | Turning of { target : int; last : Place.t; left : int }
  | Aiming of {
      target : int;
      last : Place.t;
      reload : int;
      halt : int;  (** until he shouts it again *)
    }
  | Going of { lure : lure; place : Place.t }
  | Looking of { lure : lure; left : int; next : float list }
      (** [next], the ways he looks after this one *)
  | Returning

type t = {
  temper : temper;
  leaves : bool;
  nerve : int;
  deaf : int;  (** for how long he heeds no other sound *)
  wary : bool;  (** he has found a dead comrade *)
  lured : int;  (** how often he has come to a decoy *)
  phase : phase;
}

let make temper ~leaves =
  {
    temper;
    leaves;
    nerve = 0;
    deaf = 0;
    wary = false;
    lured = 0;
    phase = On_round;
  }

let calm t =
  match t.phase with
  | On_round -> true
  | Turning _ | Aiming _ | Going _ | Looking _ | Returning -> false

let holds t =
  match t.phase with
  | Aiming { target; _ } | Turning { target; _ } -> Some target
  | On_round | Going _ | Looking _ | Returning -> None

let aiming_at t =
  match t.phase with
  | Aiming { target; _ } -> Some target
  | On_round | Turning _ | Going _ | Looking _ | Returning -> None

(* All in ticks, and distances as the original's: docs/rules.md. *)
let turning = 5
let halt_again = 40
let reload = 15

(* A nest's gun: ten bullets, a tick each, and ten ticks of rest. *)
let burst_and_rest = 20
let too_near = 50.
let caught = 30.
let side = 30
let stare = 100
let deafness = 15
let beyond_print = 50.
let fooled = 2

(* For how long one beside a decoy stares at it. *)
let puzzled = 400
let distance (a : Place.t) (b : Place.t) = Float.hypot (b.x -. a.x) (b.y -. a.y)

let towards (a : Place.t) (b : Place.t) =
  Float.atan2 (b.y -. a.y) (b.x -. a.x) *. 180. /. Float.pi

let limit t =
  match t.temper with
  | Nervous threshold -> Int.max 1 threshold
  (* One that takes no prisoners waits for nothing. *)
  | Patient { moves; approaches = _ } -> Int.max 0 moves
  | At_sight { settles } -> settles

let roused t = t.nerve >= limit t

let nerve t senses =
  let full = 20 * limit t in
  let at_once (seen : seen) =
    seen.wanted
    ||
    match t.temper with
    | Nervous _ -> distance senses.at seen.at < too_near
    | At_sight _ -> false
    | Patient { approaches; moves = _ } ->
        approaches && distance senses.at seen.at < caught
  in
  if senses.hurt || List.exists at_once senses.seen then full
  else
    match t.temper with
    | Nervous threshold ->
        let of_one (seen : seen) =
          Float.to_int (2. *. seen.moved *. seen.moved)
          + if t.wary then threshold / 25 else 0
        in
        let grown =
          List.fold_left (fun sum seen -> sum + of_one seen) t.nerve senses.seen
        in
        Int.max 0 (Int.min full grown - 1)
    | At_sight { settles } when List.is_empty senses.seen ->
        (* He is as sure of him again for 10 ticks. *)
        Int.max 0 (t.nerve - Int.max 1 (settles / 10))
    | At_sight { settles } -> Int.min settles (t.nerve + 1)
    | Patient _ when List.is_empty senses.seen -> 0
    | Patient _ ->
        if List.exists (fun (seen : seen) -> seen.moved > 1.) senses.seen then
          t.nerve + 1
        else t.nerve

let nearest senses =
  let by_distance (a : seen) (b : seen) =
    Float.compare (distance senses.at a.at) (distance senses.at b.at)
  in
  match List.sort by_distance senses.seen with
  | first :: _ -> Some first
  | [] -> None

let strength = function
  | Print -> 1
  | Body -> 2
  | Sound | Decoy -> 3
  | Enemy -> 4

let busy_with = function
  | On_round | Returning -> 0
  | Going { lure; _ } | Looking { lure; _ } -> strength lure
  | Turning _ | Aiming _ -> 5

(* Goes there, or looks that way from where he is. *)
let drawn t senses lure place =
  if t.leaves then ({ t with phase = Going { lure; place } }, [ Run_to place ])
  else
    ( { t with phase = Looking { lure; left = stare; next = [] } },
      [ Stop; Face (towards senses.at place) ] )

let target_again senses target =
  List.find_opt (fun (seen : seen) -> Int.equal seen.who target) senses.seen

let aim t senses ~random ~last ~reload:left ~halt (seen : seen option) =
  match seen with
  | None ->
      let t, acts = drawn t senses Enemy last in
      (t, Shout Who_goes_there :: acts)
  | Some seen ->
      let fires = roused t && left = 0 in
      let moves =
        match t.temper with
        | At_sight _ -> true
        | Nervous _ | Patient _ -> seen.moved > 0.
      in
      let halts = (not (roused t)) && moves && halt = 0 in
      let comes =
        match t.temper with
        | Patient { approaches; moves = _ } -> approaches && not (roused t)
        | Nervous _ | At_sight _ -> false
      in
      let phase =
        Aiming
          {
            target = seen.who;
            last = seen.at;
            reload =
              (if fires then
                 match t.temper with
                 | At_sight _ -> burst_and_rest - 1
                 | Nervous _ | Patient _ -> reload - 1 + (abs random mod 6)
               else Int.max 0 (left - 1));
            halt = (if halts then halt_again else Int.max 0 (halt - 1));
          }
      in
      ( { t with phase },
        (if comes then [ Walk_to seen.at ]
         else [ Stop; Face (towards senses.at seen.at) ])
        @ (if halts then [ Shout Halt ] else [])
        @ if fires then [ Fire_at seen.who ] else [] )

let looks_round t lure =
  ( { t with phase = Looking { lure; left = side; next = [ 90.; 180.; 270. ] } },
    [ Stop; Face 0. ] )

(* He walks on from a footprint the way it points. At his post he only looks
   that way. That he walks, and does not run, is a guess. *)
let follows_print t (at, angle) =
  if t.leaves then
    let turn = angle *. Float.pi /. 180. in
    let place =
      {
        at with
        Place.x = (at : Place.t).x +. (beyond_print *. cos turn);
        y = at.y +. (beyond_print *. sin turn);
      }
    in
    ({ t with phase = Going { lure = Print; place } }, [ Walk_to place ])
  else
    ( { t with phase = Looking { lure = Print; left = 125; next = [] } },
      [ Stop; Face angle ] )

let patrols t =
  match t.temper with Patient _ -> true | Nervous _ | At_sight _ -> false

(* With nobody in sight. *)
let look_about t senses =
  match (senses.heard, senses.body, senses.print) with
  | Some place, _, _ when t.deaf = 0 && strength Sound >= busy_with t.phase ->
      drawn { t with deaf = deafness } senses
        (if senses.decoy then Decoy else Sound)
        place
  | _, Some place, _ when (not t.wary) && busy_with t.phase < strength Body ->
      let t, acts = drawn { t with wary = true } senses Body place in
      (t, Shout Body_found :: acts)
  | _, _, Some print when strength Print >= busy_with t.phase ->
      follows_print t print
  | (Some _ | None), _, _ -> (
      match t.phase with
      | On_round -> (t, [])
      | Returning -> (
          match senses.way with
          | `Going -> (t, [])
          | `There | `Blocked -> ({ t with phase = On_round }, []))
      | Going { lure; place } -> (
          match senses.way with
          | `Going -> (t, [])
          | `There -> (
              match lure with
              | Decoy when patrols t && t.lured >= fooled ->
                  ( { t with lured = 0; phase = Returning },
                    [
                      Stop;
                      Face (towards senses.at place);
                      Shoot_decoy place;
                      Resume;
                    ] )
              (* Nothing else that he hears is of interest meanwhile. *)
              | Decoy ->
                  ( {
                      t with
                      lured = t.lured + 1;
                      deaf = puzzled;
                      phase = Looking { lure; left = puzzled; next = [] };
                    },
                    [ Stop; Face (towards senses.at place) ] )
              | Body | Sound | Enemy | Print -> looks_round t lure)
          | `Blocked ->
              ( { t with phase = Looking { lure; left = stare; next = [] } },
                [ Stop; Face (towards senses.at place) ] ))
      | Looking { lure; left; next } when left > 1 ->
          ({ t with phase = Looking { lure; left = left - 1; next } }, [])
      | Looking { lure; left = _; next = way :: next } ->
          ({ t with phase = Looking { lure; left = side; next } }, [ Face way ])
      | Looking { lure; left = _; next = [] } ->
          let cry =
            match lure with
            | Body -> [ Shout Alarm ]
            | Sound | Decoy | Enemy | Print -> []
          in
          ({ t with phase = Returning }, cry @ [ Resume ])
      | Turning _ | Aiming _ -> (t, []))

let tick ~random senses t =
  let t = { t with nerve = nerve t senses; deaf = Int.max 0 (t.deaf - 1) } in
  match (t.phase, nearest senses) with
  | Turning { target; last; left }, _ when left > 1 ->
      let last =
        Option.fold (target_again senses target) ~none:last
          ~some:(fun (seen : seen) -> seen.at)
      in
      ({ t with phase = Turning { target; last; left = left - 1 } }, [])
  | Turning { last; _ }, nearest ->
      aim t senses ~random ~last ~reload:0 ~halt:halt_again nearest
  | Aiming { last; reload; halt; _ }, nearest ->
      aim t senses ~random ~last ~reload ~halt nearest
  | (On_round | Going _ | Looking _ | Returning), Some seen ->
      ( {
          t with
          phase = Turning { target = seen.who; last = seen.at; left = turning };
        },
        [ Stop; Shout Halt; Face (towards senses.at seen.at) ] )
  | (On_round | Going _ | Looking _ | Returning), None -> look_about t senses

(* {1 In a kept game} *)

let lure_form =
  {
    Form.write =
      (fun lure ->
        Form.Word
          (match lure with
          | Print -> "print"
          | Body -> "body"
          | Sound -> "sound"
          | Decoy -> "decoy"
          | Enemy -> "enemy"));
    read =
      (function
      | Word "print" -> Some Print
      | Word "body" -> Some Body
      | Word "sound" -> Some Sound
      | Word "decoy" -> Some Decoy
      | Word "enemy" -> Some Enemy
      | Word _ | List _ -> None);
  }

let phase_form =
  let int = Form.int and place = Form.place in
  let ways = Form.list Form.float in
  let write phase =
    let parts =
      match phase with
      | On_round -> [ Form.Word "on-round" ]
      | Turning { target; last; left } ->
          [ Word "turning"; int.write target; place.write last; int.write left ]
      | Aiming { target; last; reload; halt } ->
          [
            Word "aiming";
            int.write target;
            place.write last;
            int.write reload;
            int.write halt;
          ]
      | Going { lure; place = there } ->
          [ Word "going"; lure_form.write lure; place.write there ]
      | Looking { lure; left; next } ->
          [
            Word "looking";
            lure_form.write lure;
            int.write left;
            ways.write next;
          ]
      | Returning -> [ Word "returning" ]
    in
    Form.List parts
  in
  let ( let* ) = Option.bind in
  let read = function
    | Form.List [ Word "on-round" ] -> Some On_round
    | List [ Word "returning" ] -> Some Returning
    | List [ Word "turning"; target; last; left ] ->
        let* target = int.read target in
        let* last = place.read last in
        let* left = int.read left in
        Some (Turning { target; last; left })
    | List [ Word "aiming"; target; last; reload; halt ] ->
        let* target = int.read target in
        let* last = place.read last in
        let* reload = int.read reload in
        let* halt = int.read halt in
        Some (Aiming { target; last; reload; halt })
    | List [ Word "going"; lure; there ] ->
        let* lure = lure_form.read lure in
        let* there = place.read there in
        Some (Going { lure; place = there })
    | List [ Word "looking"; lure; left; next ] ->
        let* lure = lure_form.read lure in
        let* left = int.read left in
        let* next = ways.read next in
        Some (Looking { lure; left; next })
    | List _ | Word _ -> None
  in
  { Form.write; read }

let parts =
  let part = Form.part in
  [
    part "nerve" Form.int (fun t -> t.nerve) (fun nerve t -> { t with nerve });
    part "deaf" Form.int (fun t -> t.deaf) (fun deaf t -> { t with deaf });
    part "wary" Form.bool (fun t -> t.wary) (fun wary t -> { t with wary });
    part "lured" Form.int (fun t -> t.lured) (fun lured t -> { t with lured });
    part "phase" phase_form (fun t -> t.phase) (fun phase t -> { t with phase });
  ]
