module Place = Formats.Place
module Sectors = Formats.Sectors

(* A way out of a sector, over one of its sides. Seen from inside, [left] and
   [right] are the side's ends. *)
type gate = { into : int; left : Place.t; right : Place.t }

(* Its corners, and the least and the most of theirs: what is not between these
   is not within it, which is all that most questions need. *)
type outline = {
  corners : Place.t array;
  west : float;
  north : float;
  east : float;
  south : float;
}

type sector = {
  outline : outline;
  slope : float * float * float;
  gates : gate list;
}

(* The shortest way bends nowhere but at the corners of what stands in it, so
   those are all there is to choose between. *)
type bend = {
  at : Place.t;
  within : int;
  seen : (int * float) list Lazy.t;
      (** the bends in a straight line from it, and how far each is *)
}

(* A side of a sector, for a look to go out by: whether one or not can walk
   there. *)
type edge = {
  on_it : float * float;
  outward : float * float;
  beyond : int option;  (** [None] at the map's edge *)
}

type block = {
  shape : outline;
  rise : float * float * float;
  edges : edge list;
  blind : bool;
  water : bool;  (** that a boat can be on *)
  snow : bool;
}

type wall = { foot : Place.t; top : Place.t }

(* A side one climbs, from its left end on the map's picture to its right one. *)
type face = {
  west_end : float * float;
  east_end : float * float;
  stands : float -> wall;
      (** under it and on top, that part of the way along it *)
  drawn_at : float -> float * float;
      (** how far down the picture it begins and ends there *)
}

type t = {
  drawn : Sectors.t;  (** what all else here is made of *)
  blocks : block array;  (** every sector *)
  sectors : sector option array;  (** [None] where one cannot stand *)
  bends : bend array;
  faces : face list;
}

(* A guess: in the original's missions, sectors side by side differ by at most
   5 where a way goes on, and by 60 and more at a wall, but for a few steps. *)
let highest_step = 10.

(* How far from a wall's corner one goes round it: a guess, since a commando is
   20 across, yet the original's own sectors leave gaps narrower than that. *)
let clearance = 3.
let height (a, b, c) ~x ~y = (a *. x) +. (b *. y) +. c
let on slope ~x ~y = { Place.x; y; z = height slope ~x ~y }
let between (a : Place.t) (b : Place.t) = Float.hypot (b.x -. a.x) (b.y -. a.y)

(* Above 0 where [c] is to the left of the line from [a] to [b], as a gate's
   [left] is, and below 0 where it is to the right. *)
let side (a : Place.t) (b : Place.t) (c : Place.t) =
  ((b.x -. a.x) *. (c.y -. a.y)) -. ((b.y -. a.y) *. (c.x -. a.x))

(* Within a hair's breadth, so that a place on a side is in both. *)
let inside corners place =
  let count = Array.length corners in
  let rec all_on ~sign n =
    n >= count
    ||
    let a = corners.(n) and b = corners.((n + 1) mod count) in
    sign *. side a b place >= -0.01 *. between a b && all_on ~sign (n + 1)
  in
  all_on ~sign:1. 0 || all_on ~sign:(-1.) 0

let outline corners =
  let most of_ =
    Array.fold_left
      (fun so_far at -> Float.max so_far (of_ at))
      neg_infinity corners
  in
  {
    corners;
    west = -.most (fun (at : Place.t) -> -.at.x);
    north = -.most (fun (at : Place.t) -> -.at.y);
    east = most (fun (at : Place.t) -> at.x);
    south = most (fun (at : Place.t) -> at.y);
  }

(* A hair's breadth grows at a sharp corner, so 1 is let past. *)
let holds { corners; west; north; east; south } (place : Place.t) =
  place.x >= west -. 1.
  && place.x <= east +. 1.
  && place.y >= north -. 1.
  && place.y <= south +. 1.
  && inside corners place

let is_at sector (place : Place.t) =
  Float.abs (height sector.slope ~x:place.x ~y:place.y -. place.z)
  <= highest_step
  && holds sector.outline place

(* Where the line from [a] to [b] goes through a gate. *)
let crossing (a : Place.t) (b : Place.t) gate slope =
  let from_left = side a b gate.left and from_right = side a b gate.right in
  let whole = from_left -. from_right in
  let part = if whole > 0. then from_left /. whole else 0.5 in
  on slope
    ~x:(gate.left.x +. (part *. (gate.right.x -. gate.left.x)))
    ~y:(gate.left.y +. (part *. (gate.right.y -. gate.left.y)))

(* Straight from [a], in sector [from], to [b]: the gates gone through, each at
   the height of what it leads into. [None] where something is in the way. *)
let straight sectors ~from (a : Place.t) (b : Place.t) =
  let rec go n crossed ~left =
    match sectors.(n) with
    | Some sector when is_at sector b -> Some (List.rev crossed)
    | Some sector when left > 0 -> (
        let out gate = side a b gate.left >= 0. && side a b gate.right <= 0. in
        match List.find_opt out sector.gates with
        | None -> None
        | Some gate -> (
            match sectors.(gate.into) with
            | None -> None
            | Some next ->
                let through = crossing a b gate next.slope in
                go gate.into (through :: crossed) ~left:(left - 1)))
    | Some _ | None -> None
  in
  go from [] ~left:(Array.length sectors)

(* A sector's sides, each by its corners' places in the list of points. *)
let sides (sector : Sectors.sector) =
  let count = Array.length sector.corners in
  List.init count (fun n ->
      (sector.corners.(n), sector.corners.((n + 1) mod count)))

let can_stand (sector : Sectors.sector) =
  sector.walkable
  && match sector.surface with Bare | Snow | Shallow -> true | Deep -> false

(* What is over each side of a sector: the sector beside it, at its height. *)
let neighbours ({ points; sectors; _ } : Sectors.t) =
  let beside = Hashtbl.create (Array.length points * 2) in
  let key (a, b) = (Int.min a b, Int.max a b) in
  Array.iteri
    (fun n sector ->
      if can_stand sector then
        List.iter (fun side -> Hashtbl.add beside (key side) n) (sides sector))
    sectors;
  fun n (a, b) ->
    let level_with other =
      List.for_all
        (fun corner ->
          let x, y = points.(corner) in
          Float.abs
            (height sectors.(n).slope ~x ~y
            -. height sectors.(other).slope ~x ~y)
          <= highest_step)
        [ a; b ]
    in
    List.find_opt
      (fun other -> other <> n && level_with other)
      (Hashtbl.find_all beside (key (a, b)))

let middle corners =
  let count = float_of_int (Array.length corners) in
  let sum of_ = Array.fold_left (fun sum p -> sum +. of_ p) 0. corners in
  {
    Place.x = sum (fun (p : Place.t) -> p.x) /. count;
    y = sum (fun (p : Place.t) -> p.y) /. count;
    z = 0.;
  }

let built over n (sector : Sectors.sector) ~points =
  let place corner =
    let x, y = points.(corner) in
    on sector.slope ~x ~y
  in
  let corners = Array.map place sector.corners in
  let gate (a, b) =
    Option.map
      (fun into ->
        let one = place a and other = place b in
        if side (middle corners) one other >= 0. then
          { into; right = one; left = other }
        else { into; right = other; left = one })
      (over n (a, b))
  in
  {
    outline = outline corners;
    slope = sector.slope;
    gates = List.filter_map gate (sides sector);
  }

(* The sectors round a corner, from one wall to the next, as a fan: a way bends
   there only if it is open more than half round. Its place is then a little
   way out, down the fan's middle. Both walls come to the same fan, so only the
   one that it opens to the left of counts. *)
let bend_round over ({ points; sectors; _ } : Sectors.t) n corner ~wall =
  let flat n =
    let x, y = points.(n) in
    { Place.x; y; z = 0. }
  in
  let tip = flat corner in
  let towards end_ =
    let at = flat end_ in
    Float.atan2 (at.y -. tip.y) (at.x -. tip.x)
  in
  (* A sector has two sides at a corner: the end of the one that is not known. *)
  let other_end n known =
    List.find_map
      (fun (a, b) ->
        if a = corner && b <> known then Some b
        else if b = corner && a <> known then Some a
        else None)
      (sides sectors.(n))
  in
  let rec fan n known ~open_ ~within ~left =
    match other_end n known with
    | None -> (open_, within)
    | Some next_end -> (
        let turn = Float.abs (towards next_end -. towards known) in
        let turn = Float.min turn ((2. *. Float.pi) -. turn) in
        let open_ = open_ +. turn and within = n :: within in
        match over n (corner, next_end) with
        | Some next when left > 0 ->
            fan next next_end ~open_ ~within ~left:(left - 1)
        | Some _ | None -> (open_, within))
  in
  let leftward =
    match other_end n wall with
    | Some next_end -> side tip (flat wall) (flat next_end) > 0.
    | None -> false
  in
  if not leftward then None
  else
    let open_, within =
      fan n wall ~open_:0. ~within:[] ~left:(Array.length sectors)
    in
    let middle = towards wall +. (open_ /. 2.) in
    (* Nearer, where there is not that much room. *)
    let rec out far =
      if far < clearance /. 100. then None
      else
        let x = tip.x +. (far *. cos middle) in
        let y = tip.y +. (far *. sin middle) in
        let there n =
          let sector = sectors.(n) in
          inside (Array.map flat sector.corners) { Place.x; y; z = 0. }
        in
        match List.find_opt there within with
        | Some n -> Some (on sectors.(n).slope ~x ~y, n)
        | None -> out (far /. 2.)
    in
    if open_ > Float.pi +. 0.001 then out clearance else None

let seen_from sectors places ~from at =
  List.filter_map
    (fun (n, place) ->
      Option.map
        (fun _ -> (n, between at place))
        (straight sectors ~from at place))
    places

let blocks ({ points; sectors; first_above; _ } : Sectors.t) =
  let beside = Hashtbl.create (Array.length points * 2) in
  let key (a, b) = (Int.min a b, Int.max a b) in
  Array.iteri
    (fun n sector ->
      List.iter (fun side -> Hashtbl.add beside (key side) n) (sides sector))
    sectors;
  let block n (sector : Sectors.sector) =
    let place corner =
      let x, y = points.(corner) in
      on sector.slope ~x ~y
    in
    let shape = Array.map place sector.corners in
    let inside = middle shape in
    let edge (a, b) =
      let one = place a and other = place b in
      let out = if side one other inside > 0. then 1. else -1. in
      {
        on_it = (one.x, one.y);
        outward = (out *. (other.y -. one.y), out *. (one.x -. other.x));
        beyond =
          (* A look goes on over the ground, not under a bridge. *)
          (let others =
             List.filter
               (fun other -> other <> n)
               (Hashtbl.find_all beside (key (a, b)))
           in
           match List.find_opt (fun other -> other < first_above) others with
           | Some other -> Some other
           | None -> (
               match others with other :: _ -> Some other | [] -> None));
      }
    in
    {
      shape = outline shape;
      rise = sector.slope;
      edges = List.map edge (sides sector);
      blind = sector.blind;
      water =
        (sector.walkable
        &&
        match sector.surface with
        | Shallow | Deep -> true
        | Bare | Snow -> false);
      snow =
        (match sector.surface with
        | Snow -> true
        | Bare | Shallow | Deep -> false);
    }
  in
  Array.mapi block sectors

(* How far from the wall he is when he begins. *)
let from_wall = 5.

(* A lower wall than this is a step. *)
let least_wall = 8.

let faces ({ points; sectors; climbed_between; _ } : Sectors.t) =
  let is_pair n other =
    List.exists (fun (a, b) -> a = n && b = other) climbed_between
  in
  let beside = Hashtbl.create (Array.length points * 2) in
  let key (a, b) = (Int.min a b, Int.max a b) in
  Array.iteri
    (fun n sector ->
      List.iter (fun side -> Hashtbl.add beside (key side) n) (sides sector))
    sectors;
  let face n (a, b) other =
    let a, b = if fst points.(a) <= fst points.(b) then (a, b) else (b, a) in
    let (ax, ay), (bx, by) = (points.(a), points.(b)) in
    let along part = (ax +. (part *. (bx -. ax)), ay +. (part *. (by -. ay))) in
    let stand n part =
      let x, y = along part in
      let sector = sectors.(n) in
      let inside =
        middle
          (Array.map
             (fun corner ->
               let x, y = points.(corner) in
               { Place.x; y; z = 0. })
             sector.corners)
      in
      (* Straight away from the wall, to the side the sector is on. *)
      let long = Float.max 0.001 (Float.hypot (bx -. ax) (by -. ay)) in
      let dx = (by -. ay) /. long and dy = (ax -. bx) /. long in
      let way =
        if ((inside.x -. x) *. dx) +. ((inside.y -. y) *. dy) > 0. then
          from_wall
        else -.from_wall
      in
      on sector.slope ~x:(x +. (way *. dx)) ~y:(y +. (way *. dy))
    in
    let one = stand n 0.5 and two = stand other 0.5 in
    if Float.abs (one.z -. two.z) <= least_wall then None
    else
      let low, high = if one.z < two.z then (n, other) else (other, n) in
      let down n part =
        let x, y = along part in
        snd (Place.projected (on sectors.(n).slope ~x ~y))
      in
      Some
        {
          west_end = (ax, ay);
          east_end = (bx, by);
          stands =
            (fun part -> { foot = stand low part; top = stand high part });
          drawn_at = (fun part -> (down high part, down low part));
        }
  in
  List.concat
    (List.mapi
       (fun n (sector : Sectors.sector) ->
         if can_stand sector then
           List.concat_map
             (fun side ->
               List.filter_map
                 (fun other ->
                   if
                     (sector.climbed || is_pair n other)
                     && other <> n
                     && can_stand sectors.(other)
                   then face n side other
                   else None)
                 (Hashtbl.find_all beside (key side)))
             (sides sector)
         else [])
       (Array.to_list sectors))

let of_sectors (ground : Sectors.t) =
  let over = neighbours ground in
  let sectors =
    Array.mapi
      (fun n sector ->
        if can_stand sector then
          Some (built over n sector ~points:ground.points)
        else None)
      ground.sectors
  in
  let round n sector =
    if can_stand sector then
      List.concat_map
        (fun (a, b) ->
          match over n (a, b) with
          | Some _ -> []
          | None ->
              List.filter_map Fun.id
                [
                  bend_round over ground n a ~wall:b;
                  bend_round over ground n b ~wall:a;
                ])
        (sides sector)
    else []
  in
  let corners = List.concat (Array.to_list (Array.mapi round ground.sectors)) in
  let places = List.mapi (fun n (at, _) -> (n, at)) corners in
  let bend n (at, within) =
    let others = List.filter (fun (other, _) -> other <> n) places in
    { at; within; seen = lazy (seen_from sectors others ~from:within at) }
  in
  {
    drawn = ground;
    blocks = blocks ground;
    sectors;
    bends = Array.of_list (List.mapi bend corners);
    faces = faces ground;
  }

(* A look's way through one sector, as distances along it. Below [horizon], as
   height for distance, what it has passed hides everything. *)
type leg = { through : block; enters : float; leaves : float; horizon : float }

(* The legs of a look from [from], the first last, and whether it got as far as
   [far] before the map's edge or a rock. *)
let legs ~through_rocks t ~within ~(from : Place.t) ~dx ~dy ~far =
  let ground_at block along =
    height block.rise ~x:(from.x +. (along *. dx)) ~y:(from.y +. (along *. dy))
  in
  let rec go block ~enters ~horizon legs ~left =
    let out =
      List.fold_left
        (fun out edge ->
          let x, y = edge.on_it and out_x, out_y = edge.outward in
          let leaving = (out_x *. dx) +. (out_y *. dy) in
          if leaving <= 0. then out
          else
            let along =
              ((out_x *. (x -. from.x)) +. (out_y *. (y -. from.y))) /. leaving
            in
            match out with
            | Some (least, _) when least <= along -> out
            | Some _ | None -> Some (along, edge))
        None block.edges
    in
    match out with
    | Some (along, edge) when along < far -> (
        let leaves = Float.max enters along in
        let legs = { through = block; enters; leaves; horizon } :: legs in
        match Option.map (fun beyond -> t.blocks.(beyond)) edge.beyond with
        | Some next when left > 0 && (through_rocks || not next.blind) ->
            let top =
              Float.max (ground_at block leaves) (ground_at next leaves)
            in
            (* At no distance at all, nothing hides anything. *)
            let horizon =
              if leaves > 0.01 then Float.max horizon ((top -. from.z) /. leaves)
              else horizon
            in
            go next ~enters:leaves ~horizon legs ~left:(left - 1)
        | Some _ | None -> (legs, false))
    | Some _ | None ->
        ({ through = block; enters; leaves = far; horizon } :: legs, true)
  in
  go within ~enters:0. ~horizon:Float.neg_infinity []
    ~left:(Array.length t.blocks)

(* The highest that is not over the place. *)
let block_of t (place : Place.t) =
  let height block = height block.rise ~x:place.x ~y:place.y in
  Array.fold_left
    (fun found block ->
      if not (holds block.shape place) then found
      else
        match found with
        | None -> Some block
        | Some other ->
            let mine = height block in
            if mine <= place.z +. highest_step && mine > height other then
              Some block
            else found)
    None t.blocks

let sees ~through_rocks t ~from (goal : Place.t) =
  let far = between from goal in
  if far < 0.01 then true
  else
    let dx = (goal.x -. from.x) /. far and dy = (goal.y -. from.y) /. far in
    match block_of t from with
    | None -> false
    | Some within -> (
        match legs ~through_rocks t ~within ~from ~dx ~dy ~far with
        | last :: _, true -> (goal.z -. from.z) /. far >= last.horizon
        | _, (true | false) -> false)

let clear t = sees ~through_rocks:false t
let flies t = sees ~through_rocks:true t

let reached t ~from (goal : Place.t) =
  let far = between from goal in
  if far < 1. then true
  else
    let dx = (goal.x -. from.x) /. far and dy = (goal.y -. from.y) /. far in
    match block_of t from with
    | None -> false
    | Some within -> (
        match legs ~through_rocks:true t ~within ~from ~dx ~dy ~far with
        | _, false | [], true -> false
        | [ _ ], true -> true
        | _ :: before :: _, true -> (goal.z -. from.z) /. far >= before.horizon)

let seen_along t ~within ~(from : Place.t) ~angle ~far ~tall =
  let turn = angle *. Float.pi /. 180. in
  let dx = cos turn and dy = sin turn in
  let place leg along =
    on leg.through.rise ~x:(from.x +. (along *. dx)) ~y:(from.y +. (along *. dy))
  in
  let seen leg =
    (* How far a thing's top is above the horizon changes evenly along it. *)
    let above along =
      (place leg along).z +. tall -. from.z
      -. if along > 0. then leg.horizon *. along else 0.
    in
    let near = above leg.enters and end_ = above leg.leaves in
    let crosses =
      leg.enters +. ((leg.leaves -. leg.enters) *. near /. (near -. end_))
    in
    let stretch a b = if a < b then Some (place leg a, place leg b) else None in
    if near >= 0. && end_ >= 0. then stretch leg.enters leg.leaves
    else if near >= 0. then stretch leg.enters crosses
    else if end_ >= 0. then stretch crosses leg.leaves
    else None
  in
  List.filter_map seen
    (List.rev (fst (legs ~through_rocks:false t ~within ~from ~dx ~dy ~far)))

let seen t ~from ~far ~tall angles =
  match block_of t from with
  | None -> List.map (fun _ -> []) angles
  | Some within ->
      List.map
        (fun angle -> seen_along t ~within ~from ~angle ~far ~tall)
        angles

let standing t =
  List.filter_map Fun.id
    (List.mapi
       (fun n sector -> Option.map (fun sector -> (n, sector)) sector)
       (Array.to_list t.sectors))

(* The one place of a slope that the map's picture shows there, if any. *)
let drawn_at (a, b, c) ~x ~y =
  let down = 40. *. Float.pi /. 180. in
  let x = float_of_int x and y = float_of_int y in
  let steep = sin down -. (b *. cos down) in
  if Float.abs steep < 0.001 then None
  else
    let y = (y +. (cos down *. ((a *. x) +. c))) /. steep in
    Some (on (a, b, c) ~x ~y)

let shown_at t ~x ~y =
  let shown (_, sector) =
    Option.bind (drawn_at sector.slope ~x ~y) (fun place ->
        if holds sector.outline place then Some place else None)
  in
  List.sort
    (fun (a : Place.t) (b : Place.t) -> Float.compare b.z a.z)
    (List.filter_map shown (standing t))

let water_at t ~x ~y =
  Array.find_map
    (fun block ->
      if not block.water then None
      else
        Option.bind (drawn_at block.rise ~x ~y) (fun place ->
            if holds block.shape place then Some place else None))
    t.blocks

let surface t (place : Place.t) =
  Array.fold_left
    (fun found block ->
      if block.water && holds block.shape place then
        let there = on block.rise ~x:place.x ~y:place.y in
        let off (at : Place.t) = Float.abs (at.z -. place.z) in
        match found with
        | Some other when off other <= off there -> found
        | Some _ | None -> Some there
      else found)
    None t.blocks

let afloat t place = Option.is_some (surface t place)

let snow t place =
  Array.exists (fun block -> block.snow && holds block.shape place) t.blocks

let stands t (place : Place.t) ~step =
  let off (at : Place.t) = Float.abs (at.z -. place.z) in
  List.fold_left
    (fun found (_, sector) ->
      let on_it = on sector.slope ~x:place.x ~y:place.y in
      if
        off on_it <= step
        && Option.fold found ~none:true ~some:(fun other ->
            off on_it < off other)
        && holds sector.outline on_it
      then Some on_it
      else found)
    None (standing t)

let sector_of t place =
  Option.map fst
    (List.find_opt (fun (_, sector) -> is_at sector place) (standing t))

(* {1 Its parts} *)

let place_of t (place : Place.t) =
  let off n =
    Float.abs (height t.blocks.(n).rise ~x:place.x ~y:place.y -. place.z)
  in
  let found = ref None in
  Array.iteri
    (fun n block ->
      if
        holds block.shape place
        && Option.fold !found ~none:true ~some:(fun other -> off n < off other)
      then found := Some n)
    t.blocks;
  !found

let within t name place =
  match (List.assoc_opt name t.drawn.zones, place_of t place) with
  | Some sectors, Some n -> List.exists (Int.equal n) sectors
  | None, _ | _, None -> false

(* The nearest side that two sectors share. *)
let side_near t (x, y) =
  let far (ax, ay) (bx, by) =
    let dx = bx -. ax and dy = by -. ay in
    let length = (dx *. dx) +. (dy *. dy) in
    let part =
      if length > 0. then
        Float.max 0.
          (Float.min 1. ((((x -. ax) *. dx) +. ((y -. ay) *. dy)) /. length))
      else 0.
    in
    Float.hypot (x -. ax -. (part *. dx)) (y -. ay -. (part *. dy))
  in
  let nearest = ref None in
  Array.iter
    (fun block ->
      let count = Array.length block.shape.corners in
      Array.iteri
        (fun n (a : Place.t) ->
          let b = block.shape.corners.((n + 1) mod count) in
          let off = far (a.x, a.y) (b.x, b.y) in
          if
            Option.fold !nearest ~none:true ~some:(fun (least, _) ->
                off < least)
          then nearest := Some (off, (a, b)))
        block.shape.corners)
    t.blocks;
  Option.map snd !nearest

let crosses ((a, b) : Place.t * Place.t) ~from to_ =
  side a b from *. side a b to_ < 0. && side from to_ a *. side from to_ b <= 0.

let shut t place =
  match place_of t place with
  | Some n -> not t.drawn.sectors.(n).walkable
  | None -> false

let same_part t a b = Option.equal Int.equal (place_of t a) (place_of t b)

let top_part t ~x ~y =
  let holding =
    List.filter
      (fun n -> holds t.blocks.(n).shape { Place.x; y; z = 0. })
      (List.init (Array.length t.blocks) (fun n ->
           Array.length t.blocks - 1 - n))
  in
  match holding with [] -> None | n :: _ -> Some (on t.blocks.(n).rise ~x ~y)

let opened t place ~open_ =
  match place_of t place with
  | Some n when not (Bool.equal t.drawn.sectors.(n).walkable open_) ->
      let sectors = Array.copy t.drawn.sectors in
      sectors.(n) <- { (sectors.(n)) with walkable = open_ };
      of_sectors { t.drawn with sectors }
  | Some _ | None -> t

let see_through t place =
  match place_of t place with
  | Some n when t.drawn.sectors.(n).blind ->
      let sectors = Array.copy t.drawn.sectors in
      sectors.(n) <- { (sectors.(n)) with blind = false };
      of_sectors { t.drawn with sectors }
  | Some _ | None -> t

module Next = Set.Make (struct
  type t = float * int

  let compare (a, m) (b, n) =
    match Float.compare a b with 0 -> Int.compare m n | order -> order
end)

(* The bends between two places, by A*: the one that is nearest, counting what
   is gone and what is left in a straight line, is looked on from next. *)
let bends t ~from ~within goal =
  let count = Array.length t.bends in
  let gone = Array.make count Float.infinity in
  let before = Array.make count None in
  let best = ref Float.infinity and last = ref None in
  let reach next ~by so_far (n, far) =
    let whole = so_far +. far in
    if whole < gone.(n) then begin
      gone.(n) <- whole;
      before.(n) <- by;
      Next.add (whole +. between t.bends.(n).at goal, n) next
    end
    else next
  in
  let rec look next =
    match Next.min_elt_opt next with
    | None -> ()
    | Some (least, _) when least >= !best -> ()
    | Some ((least, n) as nearest) ->
        let next = Next.remove nearest next in
        let bend = t.bends.(n) in
        let left = between bend.at goal in
        (* A shorter way to it was found since. *)
        if least > gone.(n) +. left then look next
        else begin
          if
            gone.(n) +. left < !best
            && Option.is_some
                 (straight t.sectors ~from:bend.within bend.at goal)
          then begin
            best := gone.(n) +. left;
            last := Some n
          end;
          look
            (List.fold_left
               (fun next seen -> reach next ~by:(Some n) gone.(n) seen)
               next (Lazy.force bend.seen))
        end
  in
  let all = List.mapi (fun n bend -> (n, bend.at)) (Array.to_list t.bends) in
  look
    (List.fold_left
       (fun next seen -> reach next ~by:None 0. seen)
       Next.empty
       (seen_from t.sectors all ~from:within from));
  let rec back n way =
    let way = t.bends.(n) :: way in
    match before.(n) with Some n -> back n way | None -> way
  in
  Option.map (fun n -> back n []) !last

let way t ~from goal =
  match (sector_of t from, sector_of t goal) with
  | None, _ | _, None -> None
  | Some within, Some _ ->
      let through =
        match straight t.sectors ~from:within from goal with
        | Some crossed -> Some (crossed @ [ goal ])
        | None ->
            let rec legs ~from ~within = function
              | [] -> straight t.sectors ~from:within from goal
              | bend :: rest ->
                  Option.bind (straight t.sectors ~from:within from bend.at)
                    (fun crossed ->
                      Option.map
                        (fun later -> crossed @ (bend.at :: later))
                        (legs ~from:bend.at ~within:bend.within rest))
            in
            Option.bind (bends t ~from ~within goal) (fun bends ->
                Option.map
                  (fun way -> way @ [ goal ])
                  (legs ~from ~within bends))
      in
      (* Two places all but one another would turn who goes there about. *)
      Option.map
        (fun way ->
          List.fold_right
            (fun place way ->
              match way with
              | next :: _ when between place next < 0.5 -> way
              | _ :: _ | [] -> place :: way)
            way [])
        through

type stage =
  | On_foot of Place.t list
  | Climb of { foot : Place.t; top : Place.t; up : bool }

let way_over t ~from goal =
  (* The nearest first; a wall once climbed is not climbed again. *)
  let rec over from walls =
    match way t ~from goal with
    | Some way -> Some [ On_foot way ]
    | None ->
        let nearest a b =
          Float.compare (between from a.foot) (between from b.foot)
        in
        List.find_map
          (fun ({ foot; top } as wall) ->
            let others = List.filter (fun other -> other != wall) walls in
            let climb ~up start landing =
              Option.bind (way t ~from start) (fun there ->
                  Option.map
                    (fun later ->
                      On_foot there :: Climb { foot; top; up } :: later)
                    (over landing others))
            in
            match climb ~up:true foot top with
            | Some legs -> Some legs
            | None -> climb ~up:false top foot)
          (List.sort nearest walls)
  in
  over from (List.map (fun face -> face.stands 0.5) t.faces)

(* The furthest down the picture is the nearest to whoever looks at it. *)
let walls_at t ~x ~y =
  let across = float_of_int x and down = float_of_int y in
  let shown face =
    let west = fst face.west_end and east = fst face.east_end in
    if across < west || across > east || east -. west < 1. then None
    else
      let part = (across -. west) /. (east -. west) in
      let top, foot = face.drawn_at part in
      let wall = face.stands part in
      (* From behind, its top is what is seen there. *)
      if down >= top && down <= foot && wall.foot.y > wall.top.y then
        Some (foot, wall)
      else None
  in
  List.filter_map shown t.faces
  |> List.sort (fun (a, _) (b, _) -> Float.compare b a)
  |> List.map snd

let up_or_down t ~from { foot; top } =
  let up = from.Place.z <= (foot.z +. top.z) /. 2. in
  Option.map
    (fun there -> [ On_foot there; Climb { foot; top; up } ])
    (way t ~from (if up then foot else top))

(* {1 In a kept game} *)

let changes t ~from =
  let change n (sector : Sectors.sector) =
    if n >= Array.length from.drawn.sectors then None
    else
      let before = from.drawn.sectors.(n) in
      if
        Bool.equal sector.walkable before.walkable
        && Bool.equal sector.blind before.blind
      then None
      else Some (n, sector.walkable, sector.blind)
  in
  List.filter_map Fun.id (Array.to_list (Array.mapi change t.drawn.sectors))

let changed t = function
  | [] -> Some t
  | changes ->
      let sectors = Array.copy t.drawn.sectors in
      if
        List.for_all
          (fun (n, _, _) -> n >= 0 && n < Array.length sectors)
          changes
      then (
        List.iter
          (fun (n, walkable, blind) ->
            sectors.(n) <- { (sectors.(n)) with walkable; blind })
          changes;
        Some (of_sectors { t.drawn with sectors }))
      else None
