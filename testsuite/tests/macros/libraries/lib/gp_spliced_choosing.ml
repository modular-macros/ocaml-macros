(* A unit that unpacks a value at the top level, and also a splice whose
   code chooses *)
let p = (module Rep.Native : Rep.S)
module X = (val p : Rep.S)
include (val $(<< if Sys.getenv_opt "CHOICE" <> None
                  then (module Rep.Native : Rep.S)
                  else (module Rep.Emulated : Rep.S) >>) : Rep.S)
