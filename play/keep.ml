module People = State.People

let ( let* ) = Option.bind
let part = Form.part
let int = Form.int
let bool = Form.bool
let float = Form.float
let word = Form.word
let place = Form.place
let option = Form.option
let list = Form.list
let pair = Form.pair
let nowhere = { Formats.Place.x = 0.; y = 0.; z = 0. }

(* {1 What one is at} *)

let errand =
  {
    Form.write =
      (fun (it : State.errand) ->
        Form.Word
          (match it with
          | Stab -> "stab"
          | Lift -> "lift"
          | Board -> "board"
          | Heal -> "heal"
          | Enter -> "enter"
          | Collect -> "collect"
          | Talk -> "talk"
          | Work -> "work"));
    read =
      (function
      | Word "stab" -> Some State.Stab
      | Word "lift" -> Some Lift
      | Word "board" -> Some Board
      | Word "heal" -> Some Heal
      | Word "enter" -> Some Enter
      | Word "collect" -> Some Collect
      | Word "talk" -> Some Talk
      | Word "work" -> Some Work
      | Word _ | List _ -> None);
  }

let uniform =
  {
    Form.write =
      (fun (it : State.uniform) ->
        Form.Word
          (match it with
          | Without -> "without"
          | Folded -> "folded"
          | Wanted -> "wanted"
          | Worn -> "worn"));
    read =
      (function
      | Word "without" -> Some State.Without
      | Word "folded" -> Some Folded
      | Word "wanted" -> Some Wanted
      | Word "worn" -> Some Worn
      | Word _ | List _ -> None);
  }

let outcome =
  {
    Form.write =
      (fun (it : State.outcome) ->
        Form.Word (match it with Won -> "won" | Lost -> "lost"));
    read =
      (function
      | Word "won" -> Some State.Won
      | Word "lost" -> Some Lost
      | Word _ | List _ -> None);
  }

let gait =
  {
    Form.write =
      (fun (it : Mission.gait) ->
        Form.Word
          (match it with
          | Walking -> "walking"
          | Running -> "running"
          | Crawling -> "crawling"));
    read =
      (function
      | Word "walking" -> Some Mission.Walking
      | Word "running" -> Some Running
      | Word "crawling" -> Some Crawling
      | Word _ | List _ -> None);
  }

let under =
  {
    Form.write =
      (fun under ->
        Form.Word (match under with `Snow -> "snow" | `Water -> "water"));
    read =
      (function
      | Word "snow" -> Some `Snow
      | Word "water" -> Some `Water
      | Word _ | List _ -> None);
  }

let deed =
  {
    Form.write =
      (fun (deed : State.deed) ->
        Form.List
          (match deed with
          | Stabs whom -> [ Word "stabs"; int.write whom ]
          | Injects whom -> [ Word "injects"; int.write whom ]
          | Lays (thing, at) -> [ Word "lays"; int.write thing; place.write at ]
          | Picks_up thing -> [ Word "picks-up"; int.write thing ]
          | Throws at -> [ Word "throws"; place.write at ]));
    read =
      (function
      | List [ Word "stabs"; whom ] ->
          let* whom = int.read whom in
          Some (State.Stabs whom)
      | List [ Word "injects"; whom ] ->
          let* whom = int.read whom in
          Some (State.Injects whom)
      | List [ Word "lays"; thing; at ] ->
          let* thing = int.read thing in
          let* at = place.read at in
          Some (State.Lays (thing, at))
      | List [ Word "picks-up"; thing ] ->
          let* thing = int.read thing in
          Some (State.Picks_up thing)
      | List [ Word "throws"; at ] ->
          let* at = place.read at in
          Some (State.Throws at)
      | List _ | Word _ -> None);
  }

let stage =
  {
    Form.write =
      (fun (stage : Ground.stage) ->
        Form.List
          (match stage with
          | On_foot places -> [ Word "on-foot"; (list place).write places ]
          | Climb { foot; top; up } ->
              [ Word "climb"; place.write foot; place.write top; bool.write up ]));
    read =
      (function
      | List [ Word "on-foot"; places ] ->
          let* places = (list place).read places in
          Some (Ground.On_foot places)
      | List [ Word "climb"; foot; top; up ] ->
          let* foot = place.read foot in
          let* top = place.read top in
          let* up = bool.read up in
          Some (Ground.Climb { foot; top; up })
      | List _ | Word _ -> None);
  }

let news =
  {
    Form.write =
      (fun (news : State.news) ->
        Form.List
          (match news with
          | Event { name; to_ } ->
              [ Word "event"; Word name; (option int).write to_ ]
          | Blown name -> [ Word "blown"; Word name ]
          | Gone name -> [ Word "gone"; Word name ]
          | Boarded name -> [ Word "boarded"; Word name ]));
    read =
      (function
      | List [ Word "event"; Word name; to_ ] ->
          let* to_ = (option int).read to_ in
          Some (State.Event { name; to_ })
      | List [ Word "blown"; Word name ] -> Some (State.Blown name)
      | List [ Word "gone"; Word name ] -> Some (State.Gone name)
      | List [ Word "boarded"; Word name ] -> Some (State.Boarded name)
      | List _ | Word _ -> None);
  }

let move =
  Form.whole
    ~usual:{ State.name = ""; since = 0.; lasts = 0.; again = false }
    [
      part "name" word
        (fun (it : State.move) -> it.name)
        (fun name (it : State.move) -> { it with name });
      part "since" float
        (fun (it : State.move) -> it.since)
        (fun since (it : State.move) -> { it with since });
      part "lasts" float
        (fun (it : State.move) -> it.lasts)
        (fun lasts (it : State.move) -> { it with lasts });
      part "again" bool
        (fun (it : State.move) -> it.again)
        (fun again (it : State.move) -> { it with again });
    ]

let cover =
  Form.whole
    ~usual:{ State.under = `Snow; since = 0; hidden = false }
    [
      part "under" under
        (fun (it : State.cover) -> it.under)
        (fun under (it : State.cover) -> { it with under });
      part "since" int
        (fun (it : State.cover) -> it.since)
        (fun since (it : State.cover) -> { it with since });
      part "hidden" bool
        (fun (it : State.cover) -> it.hidden)
        (fun hidden (it : State.cover) -> { it with hidden });
    ]

let climb =
  Form.whole
    ~usual:{ State.foot = nowhere; top = nowhere; up = false; gone = 0. }
    [
      part "foot" place
        (fun (it : State.climb) -> it.foot)
        (fun foot (it : State.climb) -> { it with foot });
      part "top" place
        (fun (it : State.climb) -> it.top)
        (fun top (it : State.climb) -> { it with top });
      part "up" bool
        (fun (it : State.climb) -> it.up)
        (fun up (it : State.climb) -> { it with up });
      part "gone" float
        (fun (it : State.climb) -> it.gone)
        (fun gone (it : State.climb) -> { it with gone });
    ]

let order_out =
  Form.whole
    ~usual:{ State.places = []; run = false; told = 0 }
    [
      part "places" (list place)
        (fun (it : State.order_out) -> it.places)
        (fun places (it : State.order_out) -> { it with places });
      part "run" bool
        (fun (it : State.order_out) -> it.run)
        (fun run (it : State.order_out) -> { it with run });
      part "told" int
        (fun (it : State.order_out) -> it.told)
        (fun told (it : State.order_out) -> { it with told });
    ]

let stay =
  Form.whole
    ~usual:{ State.house = 0; spent = 0; out = None }
    [
      part "house" int
        (fun (it : State.stay) -> it.house)
        (fun house (it : State.stay) -> { it with house });
      part "spent" int
        (fun (it : State.stay) -> it.spent)
        (fun spent (it : State.stay) -> { it with spent });
      part "out" (option order_out)
        (fun (it : State.stay) -> it.out)
        (fun out (it : State.stay) -> { it with out });
    ]

let shot_at =
  Form.whole
    ~usual:{ State.spot = nowhere; whom = None }
    [
      part "spot" place
        (fun (it : State.shot_at) -> it.spot)
        (fun spot (it : State.shot_at) -> { it with spot });
      part "whom" (option int)
        (fun (it : State.shot_at) -> it.whom)
        (fun whom (it : State.shot_at) -> { it with whom });
    ]

let burst =
  Form.whole
    ~usual:
      {
        State.aim = nowhere;
        shots = 1;
        left = 0;
        arc = 0.;
        every = 1;
        damage = 0;
      }
    [
      part "aim" place
        (fun (it : State.burst) -> it.aim)
        (fun aim (it : State.burst) -> { it with aim });
      part "shots" int
        (fun (it : State.burst) -> it.shots)
        (fun shots (it : State.burst) -> { it with shots });
      part "left" int
        (fun (it : State.burst) -> it.left)
        (fun left (it : State.burst) -> { it with left });
      part "arc" float
        (fun (it : State.burst) -> it.arc)
        (fun arc (it : State.burst) -> { it with arc });
      part "every" int
        (fun (it : State.burst) -> it.every)
        (fun every (it : State.burst) -> { it with every });
      part "damage" int
        (fun (it : State.burst) -> it.damage)
        (fun damage (it : State.burst) -> { it with damage });
    ]

(* {1 Who is there} *)

(* What changes of the man himself: how he looks, and where he is. *)
let man =
  let of_man get set =
    ( (fun (body : State.body) -> get body.man),
      fun it (body : State.body) -> { body with man = set it body.man } )
  in
  let one name form get set =
    let get, set = of_man get set in
    part name form get set
  in
  [
    one "walk" Walk.form
      (fun (man : Mission.one) -> man.walk)
      (fun walk man -> { man with walk });
    one "gait" gait
      (fun (man : Mission.one) -> man.gait)
      (fun gait man -> { man with gait });
    one "looks" word
      (fun (man : Mission.one) -> man.animation)
      (fun animation man -> { man with animation });
  ]

let parts =
  [
    part "like" (option int)
      (fun (body : State.body) -> body.like)
      (fun like (body : State.body) -> { body with like });
    part "life" int
      (fun (body : State.body) -> body.life)
      (fun life (body : State.body) -> { body with life });
    part "dead" bool
      (fun (body : State.body) -> body.dead)
      (fun dead (body : State.body) -> { body with dead });
    part "gone" bool
      (fun (body : State.body) -> body.gone)
      (fun gone (body : State.body) -> { body with gone });
    part "carried" bool
      (fun (body : State.body) -> body.carried)
      (fun carried (body : State.body) -> { body with carried });
    part "packed-by" (option int)
      (fun (body : State.body) -> body.packed_by)
      (fun packed_by (body : State.body) -> { body with packed_by });
    part "folds"
      (option (pair int int))
      (fun (body : State.body) -> body.folds)
      (fun folds (body : State.body) -> { body with folds });
    part "round" (option Walk.form)
      (fun (body : State.body) -> body.round)
      (fun round (body : State.body) -> { body with round });
    part "bound" (option place)
      (fun (body : State.body) -> body.bound)
      (fun bound (body : State.body) -> { body with bound });
    part "blocked" bool
      (fun (body : State.body) -> body.blocked)
      (fun blocked (body : State.body) -> { body with blocked });
    part "held" (option word)
      (fun (body : State.body) -> body.held)
      (fun held (body : State.body) -> { body with held });
    part "carries" (option int)
      (fun (body : State.body) -> body.carries)
      (fun carries (body : State.body) -> { body with carries });
    part "errand"
      (option (Form.triple errand int bool))
      (fun (body : State.body) -> body.errand)
      (fun errand (body : State.body) -> { body with errand });
    part "doing" (option move)
      (fun (body : State.body) -> body.doing)
      (fun doing (body : State.body) -> { body with doing });
    part "deed"
      (option (pair int deed))
      (fun (body : State.body) -> body.deed)
      (fun deed (body : State.body) -> { body with deed });
    part "rest" int
      (fun (body : State.body) -> body.rest)
      (fun rest (body : State.body) -> { body with rest });
    part "rounds"
      (list (pair word int))
      (fun (body : State.body) -> body.rounds)
      (fun rounds (body : State.body) -> { body with rounds });
    part "owns" (list word)
      (fun (body : State.body) -> body.owns)
      (fun owns (body : State.body) -> { body with owns });
    part "ticks" (option int)
      (fun (body : State.body) -> body.ticks)
      (fun ticks (body : State.body) -> { body with ticks });
    part "laid" (option int)
      (fun (body : State.body) -> body.laid)
      (fun laid (body : State.body) -> { body with laid });
    part "set" bool
      (fun (body : State.body) -> body.set)
      (fun set (body : State.body) -> { body with set });
    part "uniform" uniform
      (fun (body : State.body) -> body.uniform)
      (fun uniform (body : State.body) -> { body with uniform });
    part "plain" word
      (fun (body : State.body) -> body.plain)
      (fun plain (body : State.body) -> { body with plain });
    part "listens"
      (option (pair int int))
      (fun (body : State.body) -> body.listens)
      (fun listens (body : State.body) -> { body with listens });
    part "burst" (option burst)
      (fun (body : State.body) -> body.burst)
      (fun burst (body : State.body) -> { body with burst });
    part "wanted" bool
      (fun (body : State.body) -> body.wanted)
      (fun wanted (body : State.body) -> { body with wanted });
    part "hurt" bool
      (fun (body : State.body) -> body.hurt)
      (fun hurt (body : State.body) -> { body with hurt });
    part "fuse" bool
      (fun (body : State.body) -> body.fuse)
      (fun fuse (body : State.body) -> { body with fuse });
    part "burns" (option int)
      (fun (body : State.body) -> body.burns)
      (fun burns (body : State.body) -> { body with burns });
    part "rides"
      (option (pair int int))
      (fun (body : State.body) -> body.rides)
      (fun rides (body : State.body) -> { body with rides });
    part "legs" (list stage)
      (fun (body : State.body) -> body.legs)
      (fun legs (body : State.body) -> { body with legs });
    part "climbs" (option climb)
      (fun (body : State.body) -> body.climbs)
      (fun climbs (body : State.body) -> { body with climbs });
    part "hurries" bool
      (fun (body : State.body) -> body.hurries)
      (fun hurries (body : State.body) -> { body with hurries });
    part "stuck" int
      (fun (body : State.body) -> body.stuck)
      (fun stuck (body : State.body) -> { body with stuck });
    part "before" place
      (fun (body : State.body) -> body.before)
      (fun before (body : State.body) -> { body with before });
    part "things" (list word)
      (fun (body : State.body) -> body.things)
      (fun things (body : State.body) -> { body with things });
    part "uses" int
      (fun (body : State.body) -> body.uses)
      (fun uses (body : State.body) -> { body with uses });
    part "cover" (option cover)
      (fun (body : State.body) -> body.cover)
      (fun cover (body : State.body) -> { body with cover });
    part "sounds" bool
      (fun (body : State.body) -> body.sounds)
      (fun sounds (body : State.body) -> { body with sounds });
    part "indoors" (option stay)
      (fun (body : State.body) -> body.indoors)
      (fun indoors (body : State.body) -> { body with indoors });
    part "follows" (option int)
      (fun (body : State.body) -> body.follows)
      (fun follows (body : State.body) -> { body with follows });
    part "door" int
      (fun (body : State.body) -> body.door)
      (fun door (body : State.body) -> { body with door });
    part "unused" int
      (fun (body : State.body) -> body.unused)
      (fun unused (body : State.body) -> { body with unused });
    part "trod" place
      (fun (body : State.body) -> body.trod)
      (fun trod (body : State.body) -> { body with trod });
    part "noticed"
      (list (pair int int))
      (fun (body : State.body) -> body.noticed)
      (fun noticed (body : State.body) -> { body with noticed });
    part "drives" (option Walk.form)
      (fun (body : State.body) -> body.drives)
      (fun drives (body : State.body) -> { body with drives });
    part "way" word
      (fun (body : State.body) -> body.way)
      (fun way (body : State.body) -> { body with way });
    part "calls"
      (option (pair int (option Route.form)))
      (fun (body : State.body) -> body.calls)
      (fun calls (body : State.body) -> { body with calls });
    part "reserve" int
      (fun (body : State.body) -> body.reserve)
      (fun reserve (body : State.body) -> { body with reserve });
    part "captive" bool
      (fun (body : State.body) -> body.captive)
      (fun captive (body : State.body) -> { body with captive });
    part "pace" float
      (fun (body : State.body) -> body.pace)
      (fun pace (body : State.body) -> { body with pace });
    part "gun" float
      (fun (body : State.body) -> body.gun)
      (fun gun (body : State.body) -> { body with gun });
    part "aims" (option shot_at)
      (fun (body : State.body) -> body.aims)
      (fun aims (body : State.body) -> { body with aims });
    part "on" bool
      (fun (body : State.body) -> body.on)
      (fun on (body : State.body) -> { body with on });
    part "wants" bool
      (fun (body : State.body) -> body.wants)
      (fun wants (body : State.body) -> { body with wants });
    part "moves" int
      (fun (body : State.body) -> body.moves)
      (fun moves (body : State.body) -> { body with moves });
    part "rings" int
      (fun (body : State.body) -> body.rings)
      (fun rings (body : State.body) -> { body with rings });
    part "busy-for" int
      (fun (body : State.body) -> body.busy_for)
      (fun busy_for (body : State.body) -> { body with busy_for });
    part "temper" int
      (fun (body : State.body) -> body.temper)
      (fun temper (body : State.body) -> { body with temper });
  ]
  @ man

(* His mind and his eyes: what is kept is what changes in them, and that a dead
   man has none. *)
let inner parts ~from now =
  match (from, now) with
  | Some from, Some now -> Form.changes parts ~from now
  | Some _, None -> Word "none"
  | None, (Some _ | None) -> List []

let outer parts ~from value =
  match (from, value) with
  | _, Form.Word "none" | None, _ -> Some None
  | Some from, (Form.List _ | Word _) ->
      Option.map Option.some (Form.changed parts ~from value)

let write_body ~(from : State.body) (body : State.body) =
  Form.List
    [
      Form.changes parts ~from body;
      inner Mind.parts ~from:from.mind body.mind;
      inner Watch.parts ~from:from.man.watch body.man.watch;
    ]

let read_body ~(from : State.body) = function
  | Form.List [ itself; mind; watch ] ->
      let* body = Form.changed parts ~from itself in
      let* mind = outer Mind.parts ~from:from.mind mind in
      let* watch = outer Watch.parts ~from:from.man.watch watch in
      Some { body with State.mind; man = { body.man with watch } }
  | List _ | Word _ -> None

(* Who was there when the mission began, or whom the program made after. *)
let begun ~(from : State.t) n like =
  match (People.find_opt n from.bodies, like) with
  | Some body, _ -> Some body
  | None, Some like -> People.find_opt like from.bodies
  | None, None -> Some (State.body_of (State.decoy nowhere))

let write_one ~from (n, (body : State.body)) =
  let* first = begun ~from n body.like in
  let value = write_body ~from:first body in
  let none = Form.List [ List []; List []; List [] ] in
  if
    People.mem n from.State.bodies
    && String.equal (Form.to_string value) (Form.to_string none)
  then None
  else Some (Form.List [ int.write n; (option int).write body.like; value ])

let read_one ~from = function
  | Form.List [ n; like; value ] ->
      let* n = int.read n in
      let* like = (option int).read like in
      let* first = begun ~from n like in
      let* body = read_body ~from:first value in
      Some (n, body)
  | List _ | Word _ -> None

(* {1 Everything else} *)

let verdict =
  Form.whole
    ~usual:{ State.outcome = Lost; why = "" }
    [
      part "outcome" outcome
        (fun (it : State.verdict) -> it.outcome)
        (fun outcome (it : State.verdict) -> { it with outcome });
      part "why" word
        (fun (it : State.verdict) -> it.why)
        (fun why (it : State.verdict) -> { it with why });
    ]

let noise =
  Form.whole
    ~usual:
      {
        State.place = nowhere;
        radius = 0.;
        by = 0;
        decoy = false;
        danger = false;
        blast = false;
      }
    [
      part "place" place
        (fun (it : State.noise) -> it.place)
        (fun place (it : State.noise) -> { it with place });
      part "radius" float
        (fun (it : State.noise) -> it.radius)
        (fun radius (it : State.noise) -> { it with radius });
      part "by" int
        (fun (it : State.noise) -> it.by)
        (fun by (it : State.noise) -> { it with by });
      part "decoy" bool
        (fun (it : State.noise) -> it.decoy)
        (fun decoy (it : State.noise) -> { it with decoy });
      part "danger" bool
        (fun (it : State.noise) -> it.danger)
        (fun danger (it : State.noise) -> { it with danger });
      part "blast" bool
        (fun (it : State.noise) -> it.blast)
        (fun blast (it : State.noise) -> { it with blast });
    ]

let blast =
  Form.whole
    ~usual:{ State.at = nowhere; since = 0. }
    [
      part "at" place
        (fun (it : State.blast) -> it.at)
        (fun at (it : State.blast) -> { it with at });
      part "since" float
        (fun (it : State.blast) -> it.since)
        (fun since (it : State.blast) -> { it with since });
    ]

let torpedo =
  Form.whole
    ~usual:{ State.at = nowhere; angle = 0.; by = 0; left = 0. }
    [
      part "at" place
        (fun (it : State.torpedo) -> it.at)
        (fun at (it : State.torpedo) -> { it with at });
      part "angle" float
        (fun (it : State.torpedo) -> it.angle)
        (fun angle (it : State.torpedo) -> { it with angle });
      part "by" int
        (fun (it : State.torpedo) -> it.by)
        (fun by (it : State.torpedo) -> { it with by });
      part "left" float
        (fun (it : State.torpedo) -> it.left)
        (fun left (it : State.torpedo) -> { it with left });
    ]

let print =
  Form.whole
    ~usual:{ State.foot = nowhere; way = 0.; age = 0. }
    [
      part "foot" place
        (fun (it : State.print) -> it.foot)
        (fun foot (it : State.print) -> { it with foot });
      part "way" float
        (fun (it : State.print) -> it.way)
        (fun way (it : State.print) -> { it with way });
      part "age" float
        (fun (it : State.print) -> it.age)
        (fun age (it : State.print) -> { it with age });
    ]

let track =
  Form.whole
    ~usual:{ State.whose = 0; spot = nowhere; points = 0.; left_at = 0 }
    [
      part "whose" int
        (fun (it : State.track) -> it.whose)
        (fun whose (it : State.track) -> { it with whose });
      part "spot" place
        (fun (it : State.track) -> it.spot)
        (fun spot (it : State.track) -> { it with spot });
      part "points" float
        (fun (it : State.track) -> it.points)
        (fun points (it : State.track) -> { it with points });
      part "left-at" int
        (fun (it : State.track) -> it.left_at)
        (fun left_at (it : State.track) -> { it with left_at });
    ]

let world =
  [
    part "verdict" (option verdict)
      (fun (t : State.t) -> t.verdict)
      (fun verdict (t : State.t) -> { t with verdict });
    part "coming"
      (option (pair int verdict))
      (fun (t : State.t) -> t.coming)
      (fun coming (t : State.t) -> { t with coming });
    part "leaving" (option int)
      (fun (t : State.t) -> t.leaving)
      (fun leaving (t : State.t) -> { t with leaving });
    part "fired" (list word)
      (fun (t : State.t) -> t.fired)
      (fun fired (t : State.t) -> { t with fired });
    part "news" (list news)
      (fun (t : State.t) -> t.news)
      (fun news (t : State.t) -> { t with news });
    part "later"
      (list (pair int word))
      (fun (t : State.t) -> t.later)
      (fun later (t : State.t) -> { t with later });
    part "siren" (option int)
      (fun (t : State.t) -> t.siren)
      (fun siren (t : State.t) -> { t with siren });
    part "sinks"
      (option (pair (list word) int))
      (fun (t : State.t) -> t.sinks)
      (fun sinks (t : State.t) -> { t with sinks });
    part "honks" (list int)
      (fun (t : State.t) -> t.honks)
      (fun honks (t : State.t) -> { t with honks });
    part "harmed" int
      (fun (t : State.t) -> t.harmed)
      (fun harmed (t : State.t) -> { t with harmed });
    part "belt" float
      (fun (t : State.t) -> t.belt)
      (fun belt (t : State.t) -> { t with belt });
    part "belt-aim" float
      (fun (t : State.t) -> t.belt_aim)
      (fun belt_aim (t : State.t) -> { t with belt_aim });
    part "part" float
      (fun (t : State.t) -> t.part)
      (fun part (t : State.t) -> { t with part });
    part "clock" int
      (fun (t : State.t) -> t.clock)
      (fun clock (t : State.t) -> { t with clock });
    part "noises" (list noise)
      (fun (t : State.t) -> t.noises)
      (fun noises (t : State.t) -> { t with noises });
    part "blasts" (list blast)
      (fun (t : State.t) -> t.blasts)
      (fun blasts (t : State.t) -> { t with blasts });
    part "flames" (list blast)
      (fun (t : State.t) -> t.flames)
      (fun flames (t : State.t) -> { t with flames });
    part "torpedoes" (list torpedo)
      (fun (t : State.t) -> t.torpedoes)
      (fun torpedoes (t : State.t) -> { t with torpedoes });
    part "craters" (list place)
      (fun (t : State.t) -> t.craters)
      (fun craters (t : State.t) -> { t with craters });
    part "prints" (list print)
      (fun (t : State.t) -> t.prints)
      (fun prints (t : State.t) -> { t with prints });
    part "tracks" (list track)
      (fun (t : State.t) -> t.tracks)
      (fun tracks (t : State.t) -> { t with tracks });
  ]

let armed = list bool
let ground = list (Form.triple int bool bool)

let write (t : State.t) ~(from : State.t) =
  Form.List
    [
      int.write (People.cardinal from.bodies);
      Form.changes world ~from t;
      armed.write (List.map (fun (trip : State.trip) -> trip.armed) t.trips);
      ground.write (Ground.changes t.ground ~from:from.ground);
      List (List.filter_map (write_one ~from) (People.bindings t.bodies));
    ]

let read value ~(from : State.t) =
  match value with
  | Form.List [ count; all; trips; changes; List bodies ] ->
      let* count = int.read count in
      if count <> People.cardinal from.bodies then None
      else
        let* t = Form.changed world ~from all in
        let* armed = armed.read trips in
        let* trips =
          if List.compare_lengths armed from.trips = 0 then
            Some
              (List.map2
                 (fun armed (trip : State.trip) -> { trip with armed })
                 armed from.trips)
          else None
        in
        let* changes = ground.read changes in
        let* ground = Ground.changed from.ground changes in
        let* bodies =
          List.fold_left
            (fun bodies value ->
              let* bodies = bodies in
              let* n, body = read_one ~from value in
              Some (People.add n body bodies))
            (Some from.bodies) bodies
        in
        Some { t with trips; ground; bodies }
  | List _ | Word _ -> None
