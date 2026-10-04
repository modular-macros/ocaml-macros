(* The code the splice builds is a structure: no choice. *)
include (val $(<< (module struct type t = bool let v = true let show = string_of_bool end : Rep.S) >>) : Rep.S)
