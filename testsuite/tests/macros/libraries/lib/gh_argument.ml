(* A functor whose body unpacks a first-class module, passed to a
   functor that does not apply it *)
module Keep (X : functor () -> Gp_fixpoint_a.S) () =
  struct let shown = "kept" end
module M = Keep (Gp_fixpoint_a.F) ()
let shown = M.shown
