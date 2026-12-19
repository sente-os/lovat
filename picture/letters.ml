let letters font words =
  List.filter_map (Formats.Font.letter font) (List.of_seq (String.to_seq words))

let width font words =
  List.fold_left
    (fun width (letter : Formats.Font.letter) -> width + letter.advance)
    0 (letters font words)

let draw canvas font ~x ~y ~ink ~paper words =
  let shades =
    Array.init 16 (fun solid ->
        Formats.Colour.on_screen
          (Formats.Colour.between paper ink ~part:(float_of_int solid /. 15.)))
  in
  let one x (letter : Formats.Font.letter) =
    for row = 0 to letter.height - 1 do
      for column = 0 to letter.width - 1 do
        Option.iter
          (fun solid ->
            Canvas.set canvas
              ~x:(x + letter.left + column)
              ~y:(y + letter.down + row)
              shades.(solid))
          (letter.solid column row)
      done
    done;
    x + letter.advance
  in
  let (_ : int) = List.fold_left one x (letters font words) in
  ()
