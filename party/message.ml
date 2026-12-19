module Form = Play.Form

let version = 1

type refusal = Other_version | Started | Full | Name_in_use | Too_slow

type from_guest =
  | Hello of { version : int; name : string }
  | Ready
  | Lead of { man : int; on : bool }
  | Order of Play.Command.t
  | Hold
  | Reached of int
  | Drifted

type from_host =
  | Welcome of { you : int }
  | Refused of refusal
  | Players of (int * string) list
  | Mission of int option
  | Leaders of (int * int) list
  | Begin of { halts : bool; state : Form.value option }
  | Tick of Play.Command.t list
  | Check of string
  | State of Form.value
  | Held of string option
  | Waits_for of string list
  | Orphans of int list

(* Processors and systems differ in the last digits of a sine, and of a product
   with something added to it. So a number is taken to its thousandth. *)
let rec rounded = function
  | Form.List values -> Form.List (List.map rounded values)
  | Word word
    when String.starts_with ~prefix:"0x" word
         || String.starts_with ~prefix:"-0x" word ->
      Word
        (Option.fold (float_of_string_opt word) ~none:word ~some:(fun number ->
             (* With no sign before a nought. *)
             Printf.sprintf "%.3f"
               ((Float.round (number *. 1000.) /. 1000.) +. 0.)))
  | Word word -> Word word

let digest value =
  Digest.to_hex (Digest.string (Form.to_string (rounded value)))

let ( let+ ) value f = Option.map f value
let ( let* ) = Option.bind

let from_guest =
  {
    Form.write =
      (function
      | Hello { version; name } ->
          Form.List
            [ Word "hello"; Form.int.write version; Form.word.write name ]
      | Ready -> List [ Word "ready" ]
      | Lead { man; on } ->
          List [ Word "lead"; Form.int.write man; Form.bool.write on ]
      | Order order -> List [ Word "order"; Play.Command.form.write order ]
      | Hold -> List [ Word "hold" ]
      | Reached tick -> List [ Word "reached"; Form.int.write tick ]
      | Drifted -> List [ Word "drifted" ]);
    read =
      (function
      | List [ Word "hello"; version; name ] ->
          let* version = Form.int.read version in
          let+ name = Form.word.read name in
          Hello { version; name }
      | List [ Word "ready" ] -> Some Ready
      | List [ Word "lead"; man; on ] ->
          let* man = Form.int.read man in
          let+ on = Form.bool.read on in
          Lead { man; on }
      | List [ Word "order"; order ] ->
          let+ order = Play.Command.form.read order in
          Order order
      | List [ Word "hold" ] -> Some Hold
      | List [ Word "reached"; tick ] ->
          let+ tick = Form.int.read tick in
          Reached tick
      | List [ Word "drifted" ] -> Some Drifted
      | List _ | Word _ -> None);
  }

let refusals =
  [
    ("other-version", Other_version);
    ("started", Started);
    ("full", Full);
    ("name-in-use", Name_in_use);
    ("too-slow", Too_slow);
  ]

let word_of = function
  | Other_version -> "other-version"
  | Started -> "started"
  | Full -> "full"
  | Name_in_use -> "name-in-use"
  | Too_slow -> "too-slow"

let players = Form.list (Form.pair Form.int Form.word)
let leaders = Form.list (Form.pair Form.int Form.int)
let orders = Form.list Play.Command.form
let mission = Form.option Form.int
let name = Form.option Form.word
let names = Form.list Form.word
let men_of = Form.list Form.int

(* As it is. *)
let value = { Form.write = Fun.id; read = Option.some }
let state = Form.option value

let from_host =
  {
    Form.write =
      (function
      | Welcome { you } -> Form.List [ Word "welcome"; Form.int.write you ]
      | Refused why -> List [ Word "refused"; Word (word_of why) ]
      | Players all -> List [ Word "players"; players.write all ]
      | Mission number -> List [ Word "mission"; mission.write number ]
      | Leaders all -> List [ Word "leaders"; leaders.write all ]
      | Begin { halts; state = from } ->
          List [ Word "begin"; Form.bool.write halts; state.write from ]
      | Tick given -> List [ Word "tick"; orders.write given ]
      | Check sum -> List [ Word "check"; Form.word.write sum ]
      | State now -> List [ Word "state"; now ]
      | Held by -> List [ Word "held"; name.write by ]
      | Waits_for who -> List [ Word "waits-for"; names.write who ]
      | Orphans men -> List [ Word "orphans"; men_of.write men ]);
    read =
      (function
      | List [ Word "welcome"; you ] ->
          let+ you = Form.int.read you in
          Welcome { you }
      | List [ Word "refused"; Word why ] ->
          let+ why = List.assoc_opt why refusals in
          Refused why
      | List [ Word "players"; all ] ->
          let+ all = players.read all in
          Players all
      | List [ Word "mission"; number ] ->
          let+ number = mission.read number in
          Mission number
      | List [ Word "leaders"; all ] ->
          let+ all = leaders.read all in
          Leaders all
      | List [ Word "begin"; halts; from ] ->
          let* halts = Form.bool.read halts in
          let+ state = state.read from in
          Begin { halts; state }
      | List [ Word "tick"; given ] ->
          let+ given = orders.read given in
          Tick given
      | List [ Word "check"; sum ] ->
          let+ sum = Form.word.read sum in
          Check sum
      | List [ Word "state"; now ] -> Some (State now)
      | List [ Word "held"; by ] ->
          let+ by = name.read by in
          Held by
      | List [ Word "waits-for"; who ] ->
          let+ who = names.read who in
          Waits_for who
      | List [ Word "orphans"; men ] ->
          let+ men = men_of.read men in
          Orphans men
      | List _ | Word _ -> None);
  }
