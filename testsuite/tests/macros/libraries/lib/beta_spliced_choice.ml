(* The code the splice builds still chooses when the unit is
   initialized: the unit may choose. *)
include (val $(<< if Sys.getenv_opt "CHOICE" <> None then (module Rep.Native : Rep.S)
                  else (module Rep.Emulated : Rep.S) >>) : Rep.S)
