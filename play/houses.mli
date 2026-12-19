(** The houses of a map that can be blown up, which its mission's script does
    not name: every one of the map's own, and what the script adds to them. *)

val add : Formats.Volumes.t -> Mission.t -> Mission.t
(** The mission with them in it, each a building known by the name its doors
    call it, but for what is something else's in the script already. *)
