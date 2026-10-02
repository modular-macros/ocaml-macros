(* A functor of another unit whose body unpacks a first-class module,
   in a submodule of that unit under a signature *)
module A = (Gs_lib.Sub : sig module F : functor () -> Gs_lib.S end)
module M = A.F ()
