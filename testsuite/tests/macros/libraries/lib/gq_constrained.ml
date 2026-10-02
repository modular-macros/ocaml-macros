(* A functor of another unit whose body unpacks a first-class module,
   bound under a signature and applied *)
module G = (Gp_fixpoint_a.F : functor () -> Gp_fixpoint_a.S)
module M = G ()
