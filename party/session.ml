type hosting = { host : Host.t; door : Link.door; lines : (int * Link.t) list }
type role = Hosting of hosting | Visiting of { line : Link.t; name : string }
type t = { guest : Guest.t; role : role; greeted : bool }

(* What a guest says is short; the state of a long mission is not. *)
let longest_from_guest = 1 lsl 16
let longest_from_host = 1 lsl 26

(* Who has knocked and says nothing is no player, but takes a place here. *)
let most_lines = 16

(* How many ticks a guest keeps in hand, so that one that comes late is not
   missed: a fifth of a second. *)
let patience = 4
let guest t = t.guest
let is_host t = match t.role with Hosting _ -> true | Visiting _ -> false

(* {1 The host} *)

(* To the host's own guest at once, and to the others over their lines. *)
let deliver t hosting told =
  let tell guest ((to_ : Host.to_), message) =
    let value = lazy (Message.from_host.write message) in
    List.iter
      (fun (number, line) ->
        match to_ with
        | One other when other <> number -> ()
        | One _ | All -> Link.send line (Lazy.force value))
      hosting.lines;
    match to_ with
    | One number when number <> Host.itself -> guest
    | One _ | All -> Guest.told guest message
  in
  { t with guest = List.fold_left tell t.guest told; role = Hosting hosting }

let host ?port ~name () =
  Result.map
    (fun door ->
      let host, told = Host.make ~name in
      let hosting = { host; door; lines = [] } in
      deliver
        {
          guest = Guest.make ~patience:0;
          role = Hosting hosting;
          greeted = true;
        }
        hosting told)
    (Link.open_door ?port ())

let hears t hosting number message =
  let host, told = Host.heard hosting.host number message in
  let hosting = { hosting with host } in
  deliver t hosting told

let with_host t f =
  match t.role with
  | Visiting _ -> t
  | Hosting hosting ->
      let host, told = f hosting.host in
      deliver t { hosting with host } told

let choose t mission = with_host t (fun host -> Host.choose host mission)

let begin_ t ~halts ~state =
  with_host t (fun host -> Host.begin_ host ~halts ~state)

let ready t ~men =
  match t.role with
  | Hosting { host; _ } -> Host.ready host ~men
  | Visiting _ -> Error Host.Nothing_chosen

let rec let_in t hosting =
  match Link.come_in hosting.door with
  | None -> { t with role = Hosting hosting }
  | Some line when List.length hosting.lines >= most_lines ->
      Link.close line;
      let_in t hosting
  | Some line ->
      let host, number = Host.came hosting.host in
      let_in t { hosting with host; lines = (number, line) :: hosting.lines }

(* One line's, and whether it is over. *)
let hear_line t (number, line) =
  let values = Link.receive line ~longest:longest_from_guest in
  let t =
    List.fold_left
      (fun t value ->
        match (Message.from_guest.read value, t.role) with
        | Some message, Hosting hosting -> hears t hosting number message
        | None, _ ->
            Link.close line;
            t
        | Some _, Visiting _ -> t)
      t values
  in
  match t.role with
  | Hosting hosting when Link.is_over line ->
      let host, told = Host.left hosting.host number in
      let lines =
        List.filter (fun (other, _) -> other <> number) hosting.lines
      in
      deliver t { hosting with host; lines } told
  | Hosting _ | Visiting _ -> t

(* The player's men who are alive. One who was to be freed is nobody's duty. *)
let living (world : Play.World.t) =
  List.filter_map
    (fun (person : Play.World.person) ->
      if Play.Mission.ours person.one && person.alive && not person.one.captive
      then Some person.number
      else None)
    (Play.World.people world)

(* {1 Anybody} *)

let say t message =
  match t.role with
  | Hosting hosting -> hears t hosting Host.itself message
  | Visiting { line; _ } ->
      Link.send line (Message.from_guest.write message);
      t

let visit ?port ~name address =
  Result.map
    (fun line ->
      {
        guest = Guest.make ~patience;
        role = Visiting { line; name };
        greeted = false;
      })
    (Link.call ?port address)

let loaded t world =
  let guest, message = Guest.loaded t.guest world in
  say { t with guest } message

let is_lost t =
  match (t.role, Guest.stage t.guest) with
  | Visiting { line; _ }, (Outside | Gathering | Choosing _ | Playing _) ->
      Link.is_over line
  | Visiting _, Refused _ | Hosting _, _ -> false

let hear_host t line name =
  let t =
    List.fold_left
      (fun t value ->
        match Message.from_host.read value with
        | Some message -> { t with guest = Guest.told t.guest message }
        | None ->
            Link.close line;
            t)
      t
      (Link.receive line ~longest:longest_from_host)
  in
  if Link.is_open line && not t.greeted then
    { (say t (Guest.hello ~name)) with greeted = true }
  else t

let after t passed =
  let t =
    match t.role with
    | Visiting { line; name } -> hear_host t line name
    | Hosting hosting -> (
        let t = let_in t hosting in
        let t = List.fold_left hear_line t hosting.lines in
        match t.role with
        | Visiting _ -> t
        | Hosting hosting ->
            let men = Option.fold (Guest.world t.guest) ~none:[] ~some:living in
            let host, told =
              Host.after hosting.host passed ~men ~state:(fun () ->
                  Guest.state t.guest)
            in
            deliver t { hosting with host } told)
  in
  let guest, gone_by = Guest.after t.guest passed in
  let tells =
    Option.fold gone_by ~none:[] ~some:(fun (gone : Guest.gone_by) ->
        gone.tells)
  in
  (List.fold_left say { t with guest } tells, gone_by)

let close t =
  match t.role with
  | Visiting { line; _ } -> Link.close line
  | Hosting { door; lines; _ } ->
      Link.close_door door;
      List.iter (fun (_, line) -> Link.close line) lines
