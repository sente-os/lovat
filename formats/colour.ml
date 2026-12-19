type t = { red : int; green : int; blue : int }

let on_screen { red; green; blue } =
  ((red lsr 3) lsl 11) lor ((green lsr 2) lsl 5) lor (blue lsr 3)

let between a b ~part =
  let mixed a b =
    a + Float.to_int (Float.round (part *. float_of_int (b - a)))
  in
  {
    red = mixed a.red b.red;
    green = mixed a.green b.green;
    blue = mixed a.blue b.blue;
  }
