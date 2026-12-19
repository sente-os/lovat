(* As the numbers of their briefings have it: Norway, Africa, Normandy and the
   Rhine. *)
let missions =
  [ 0; 1; 2; 3; 6; 7; 18 ] @ [ 8; 9; 4; 15; 13 ] @ [ 5; 19; 16 ]
  @ [ 10; 12; 11; 17; 20 ]

let training = [ 21; 22; 23; 24; 25; 26 ]
let is_training mission = List.exists (Int.equal mission) training

let next mission =
  let rec after = function
    | first :: second :: _ when Int.equal first mission -> Some second
    | _ :: rest -> after rest
    | [] -> None
  in
  after missions

let first = 0
let place mission = List.find_index (Int.equal mission) missions

(* The file of the mission before the last says so, as RANGOSUPERACION. *)
let rank_for = function 20 -> 5 | _ -> 0
