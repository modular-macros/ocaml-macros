(* The code the splice builds reads a value, which its unit chose when
   it was initialized: the unit may choose. *)
include (val $(<< Rep.chosen >>) : Rep.S)
