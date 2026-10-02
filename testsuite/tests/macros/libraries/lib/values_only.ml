(* An unpack at a signature of values only chooses no representation. *)
module type R = sig val name : string end
include (val if Sys.getenv_opt "CHOICE" <> None
             then (module struct let name = "a" end : R)
             else (module struct let name = "b" end : R) : R)
