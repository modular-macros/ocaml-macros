(* The representation of t is chosen when the unit is initialized. *)
module type S = sig type t val v : t end
include (val if Sys.opaque_identity true
             then (module struct type t = int let v = 1 end : S)
             else (module struct type t = bool let v = true end : S) : S)
