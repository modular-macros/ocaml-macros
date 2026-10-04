(* The code the splice builds packs a component of the result of a
   functor application: the unit may choose. *)
include (val $(<< let module R = Rep_mod.F (Rep.Native) in
                  (module R.N : Rep.S) >>)
           : Rep.S)
