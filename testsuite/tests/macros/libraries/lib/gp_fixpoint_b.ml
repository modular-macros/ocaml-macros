(* A functor of another unit whose body applies Gp_fixpoint_a.F *)
module G (X : sig end) () = Gp_fixpoint_a.F ()
