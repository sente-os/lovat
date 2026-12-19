type t = {
  volume : int;
  halts : bool;
  speaks : bool;
  warns : bool;
  ambient : bool;
  player : string;
  server : string;
  merits : (int * int) list;
}

let loudest = 10

let usual =
  {
    volume = loudest;
    halts = false;
    speaks = true;
    warns = true;
    ambient = true;
    player = "";
    server = "";
    merits = [];
  }

let won t ~mission ~merit =
  let before =
    Option.value (List.assoc_opt mission t.merits) ~default:Int.min_int
  in
  let rest =
    List.filter (fun (other, _) -> not (Int.equal other mission)) t.merits
  in
  { t with merits = (mission, Int.max before merit) :: rest }

let read t line =
  match String.split_on_char ' ' (String.trim line) with
  | [ "volume"; n ] -> (
      match int_of_string_opt n with
      | Some volume when 0 <= volume && volume <= loudest -> { t with volume }
      | Some _ | None -> t)
  | [ "halts"; is ] ->
      { t with halts = Option.value (bool_of_string_opt is) ~default:t.halts }
  | [ "speaks"; is ] ->
      { t with speaks = Option.value (bool_of_string_opt is) ~default:t.speaks }
  | [ "warns"; is ] ->
      { t with warns = Option.value (bool_of_string_opt is) ~default:t.warns }
  | [ "ambient"; is ] ->
      {
        t with
        ambient = Option.value (bool_of_string_opt is) ~default:t.ambient;
      }
  | "player" :: words -> { t with player = String.concat " " words }
  | [ "server"; server ] -> { t with server }
  | [ "won"; mission; merit ] -> (
      match (int_of_string_opt mission, int_of_string_opt merit) with
      | Some mission, Some merit -> won t ~mission ~merit
      | Some _, None | None, _ -> t)
  | _ -> t

let of_string text = List.fold_left read usual (String.split_on_char '\n' text)

let to_string t =
  String.concat ""
    (Printf.sprintf "volume %d\nhalts %b\nspeaks %b\nwarns %b\nambient %b\n"
       t.volume t.halts t.speaks t.warns t.ambient
    :: Printf.sprintf "player %s\nserver %s\n" t.player t.server
    :: List.rev_map
         (fun (mission, merit) -> Printf.sprintf "won %d %d\n" mission merit)
         t.merits)

let merit t =
  List.fold_left
    (fun all (mission, merit) ->
      if Campaign.is_training mission then all else all + merit)
    0 t.merits

let highest_rank = 10
let rank t = Int.min highest_rank (merit t / 6)

(* They are the same where they are written alike. *)
let equal a b = String.equal (to_string a) (to_string b)

let reached t =
  let is_won mission = List.mem_assoc mission t.merits in
  List.filter
    (fun mission ->
      mission = Campaign.first || is_won mission
      || List.exists
           (fun (won, _) ->
             Option.equal Int.equal (Campaign.next won) (Some mission)
             && Campaign.rank_for mission <= rank t)
           t.merits)
    Campaign.missions

(* The most that one mission gives. *)
let full_merit = 3

(* A password has the sum alone, so it is shared out evenly. *)
let arrived t ~mission ~merit =
  let before = Option.value (Campaign.place mission) ~default:0 in
  let share n = Int.min full_merit ((merit + before - 1 - n) / before) in
  List.filteri (fun n _ -> n < before) Campaign.missions
  |> List.mapi (fun n mission -> (mission, share n))
  |> List.fold_left (fun t (mission, merit) -> won t ~mission ~merit) t

let folder ~home =
  List.fold_left Filename.concat home [ "config"; "settings"; "Commandos" ]

let file folder = Filename.concat folder "settings"

let load ~folder =
  match In_channel.with_open_bin (file folder) In_channel.input_all with
  | text -> of_string text
  | exception Sys_error _ -> usual

let rec make_folder path =
  if not (Sys.file_exists path) then (
    make_folder (Filename.dirname path);
    Sys.mkdir path 0o755)

(* Written beside it first, so that a full disk leaves the old one. *)
let write path text =
  let written = path ^ ".new" in
  match
    make_folder (Filename.dirname path);
    Out_channel.with_open_bin written (fun channel ->
        Out_channel.output_string channel text);
    Sys.rename written path
  with
  | () -> Ok ()
  | exception Sys_error message -> Error message

let save ~folder t = write (file folder) (to_string t)
