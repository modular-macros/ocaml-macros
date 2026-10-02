(* Unpacking a packed structure evaluates the structure: no choice. *)
include (val (module struct type t = float let v = 2.5 let show = string_of_float end : Rep.S) : Rep.S)
