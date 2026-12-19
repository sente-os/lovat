(* 255 and a count are clear; 254, a count and that many colours are half
   shown; any other count and its colours are whole. *)
let read data ~pixels =
  let colours = Bytes.make pixels '\000' in
  let cover = Bytes.make pixels '\000' in
  let length = String.length data in
  let rec run ~from ~at =
    if from = length then if at = pixels then Some (colours, cover) else None
    else
      match Char.code data.[from] with
      | 255 when from + 1 < length ->
          run ~from:(from + 2) ~at:(at + Char.code data.[from + 1])
      | 254 when from + 1 < length ->
          coloured ~from:(from + 2) ~at
            ~count:(Char.code data.[from + 1])
            '\001'
      | 254 | 255 -> None
      | count -> coloured ~from:(from + 1) ~at ~count '\002'
  and coloured ~from ~at ~count shown =
    if from + count > length || at + count > pixels then None
    else (
      Bytes.blit_string data from colours at count;
      Bytes.fill cover at count shown;
      run ~from:(from + count) ~at:(at + count))
  in
  run ~from:0 ~at:0
