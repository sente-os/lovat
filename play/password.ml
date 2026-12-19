(* Five characters. The first four are a number in base 35, the least digit
   first, and the last is there to find mistakes. Of the number's 20 bits the
   lowest says whether the others have an odd number of ones; where they have,
   the others are turned over. They hold, from the lowest, 9 bits of merit, 4
   for the level, and the mission's place with 20 for each kind of game before
   its own. Two fixed numbers hide all of it. *)

let digits = "P4JBCN3YV8FGH2IA6KLT1XWDMO7Q9ER5SUZ"
let base = String.length digits
let outer = 0x04c40
let inner = 0x44558
let bits n = (1 lsl n) - 1

(* A campaign by one player, the only one there are passwords for here. *)
let campaign = 1
let per_kind = 20

let is_odd value =
  let rec ones value =
    if value = 0 then 0 else (value land 1) + ones (value lsr 1)
  in
  ones value land 1 = 1

let check value =
  digits.[((value lsr 15) + (value lsr 10) + (value lsr 5)) land 31]

let make ~mission ~merit =
  match Campaign.place mission with
  | None | Some 0 -> None
  | Some place ->
      let held =
        (((campaign * per_kind) + place) lsl 13)
        lor Int.max 0 (Int.min merit (bits 9))
      in
      let odd = is_odd held in
      let hidden = held lxor inner in
      let hidden = if odd then lnot hidden land bits 19 else hidden in
      let value = (hidden lsl 1) lor Bool.to_int odd lxor outer in
      let rec digit value n =
        if n = 0 then digits.[value mod base] else digit (value / base) (n - 1)
      in
      Some
        (String.init 5 (fun n -> if n = 4 then check value else digit value n))

let digit c =
  match Char.uppercase_ascii c with
  | '0' -> String.index_opt digits 'O'
  | c -> String.index_opt digits c

let read word =
  let number =
    String.fold_right
      (fun c value ->
        match (digit c, value) with
        | Some digit, Some value -> Some ((value * base) + digit)
        | Some _, None | None, (Some _ | None) -> None)
      (String.sub word 0 (Int.min 4 (String.length word)))
      (Some 0)
  in
  match number with
  | Some value
    when String.length word = 5
         && Option.equal Int.equal
              (digit word.[4])
              (String.index_opt digits (check value)) ->
      let shown = value lxor outer land bits 20 in
      let odd = shown land 1 = 1 in
      let hidden = shown lsr 1 in
      let hidden = if odd then lnot hidden land bits 19 else hidden in
      let held = hidden lxor inner in
      if Bool.equal (is_odd held) odd then
        List.nth_opt Campaign.missions ((held lsr 13) mod per_kind)
        |> Option.map (fun mission -> (mission, held land bits 9))
      else None
  | Some _ | None -> None
