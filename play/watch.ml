module Place = Formats.Place

type eyes = { range : float; angle : float; sweep : float; period : float }

let usual = { range = 800.; angle = 70.; sweep = 50.; period = 100. }

type t = {
  eyes : eyes;
  ticks : float;
  held : (Place.t * int) option;
      (** where someone was seen, and how many looks ago *)
}

type seen = { at : Place.t; lying : bool; stoops : bool }
type patch = { outline : Place.t list; near : bool }

(* The original too begins by the name, at another moment. *)
let make eyes ~name =
  let ticks = float_of_int (Hashtbl.hash name mod 100) /. 100. *. eyes.period in
  { eyes; ticks; held = None }

let tall = 29.
let lying_down = tall /. 8.

(* How far a man's body reaches to each side. *)
let half_across = 10.

(* One who lies down is seen from this part of the range. *)
let lying_range = 0.5

(* He is lost once this many looks have not found him. *)
let looks_to_lose = 4

let facing t ~(at : Place.t) ~body =
  match t.held with
  | Some (place, _) ->
      Float.atan2 (place.y -. at.y) (place.x -. at.x) *. 180. /. Float.pi
  | None when t.eyes.period > 0. ->
      body +. (t.eyes.sweep *. sin (2. *. Float.pi *. t.ticks /. t.eyes.period))
  | None -> body

let range t = t.eyes.range
let raised (at : Place.t) by = { at with z = at.z +. by }

let within_angle t ~(at : Place.t) ~body (place : Place.t) =
  let dx = place.x -. at.x and dy = place.y -. at.y in
  let part direction =
    let turn = direction *. Float.pi /. 180. in
    (dx *. cos turn) +. (dy *. sin turn)
  in
  let facing = facing t ~at ~body and half = t.eyes.angle /. 2. in
  (* How far inside each side of the angle he is. *)
  part facing > 0.
  && part (facing -. half +. 90.) > -.half_across
  && part (facing +. half -. 90.) > -.half_across

let sees ground t ~(at : Place.t) ~body seen =
  let far = Float.hypot (seen.at.x -. at.x) (seen.at.y -. at.y) in
  let range = t.eyes.range *. if seen.lying then lying_range else 1. in
  far < range
  && within_angle t ~at ~body seen.at
  && Ground.clear ground ~from:(raised at tall)
       (raised seen.at
          (if seen.lying then lying_down
           else if seen.stoops then tall /. 2.
           else tall))

let look t seen =
  let held =
    match (seen, t.held) with
    | Some place, _ -> Some (place, 0)
    | None, Some (place, looks) when looks + 1 < looks_to_lose ->
        Some (place, looks + 1)
    | None, (Some _ | None) -> None
  in
  { t with ticks = t.ticks +. 1.; held }

let watching t = Option.is_some t.held

(* As fine as a view's edge need be: 7 of the ground at the usual range. *)
let ray_width = 0.5

let view ground t ~at ~body =
  let facing = facing t ~at ~body in
  let rays = Float.to_int (Float.round (t.eyes.angle /. ray_width)) in
  let width = t.eyes.angle /. float_of_int (Int.max 1 rays) in
  let wide = tan (width /. 2. *. Float.pi /. 180.) in
  let half = t.eyes.range *. lying_range in
  let angle n =
    facing -. (t.eyes.angle /. 2.) +. ((float_of_int n +. 0.5) *. width)
  in
  let ray angle stretches =
    let turn = angle *. Float.pi /. 180. in
    let patch ~near (a : Place.t) (b : Place.t) =
      let corner (place : Place.t) side =
        let out =
          side *. wide *. Float.hypot (place.x -. at.Place.x) (place.y -. at.y)
        in
        {
          place with
          x = place.x -. (out *. sin turn);
          y = place.y +. (out *. cos turn);
        }
      in
      {
        outline = [ corner a (-1.); corner b (-1.); corner b 1.; corner a 1. ];
        near;
      }
    in
    let cut ((a : Place.t), (b : Place.t)) =
      let far (place : Place.t) =
        Float.hypot (place.x -. at.Place.x) (place.y -. at.y)
      in
      let from = far a and until = far b in
      if until <= half then [ patch ~near:true a b ]
      else if from >= half then [ patch ~near:false a b ]
      else
        let part = (half -. from) /. (until -. from) in
        let between a b = a +. ((b -. a) *. part) in
        let middle =
          {
            Place.x = between a.x b.x;
            y = between a.y b.y;
            z = between a.z b.z;
          }
        in
        [ patch ~near:true a middle; patch ~near:false middle b ]
    in
    List.concat_map cut stretches
  in
  let angles = List.init rays angle in
  let stretches =
    Ground.seen ground ~from:(raised at tall) ~far:t.eyes.range ~tall angles
  in
  List.concat (List.map2 ray angles stretches)

let parts =
  [
    Form.part "ticks" Form.float
      (fun t -> t.ticks)
      (fun ticks t -> { t with ticks });
    Form.part "held"
      (Form.option (Form.pair Form.place Form.int))
      (fun t -> t.held)
      (fun held t -> { t with held });
  ]
