(* A functor of the unit whose body applies a functor of another unit
   whose body unpacks a first-class module *)
module G () = Gs_lib.F ()
module M = G ()
