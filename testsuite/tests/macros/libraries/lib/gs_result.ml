(* A functor of another unit whose body unpacks a first-class module,
   bound in the result of a functor under a signature *)
module Mk (X : sig end) : sig module F : functor () -> Gs_lib.S end =
  struct module F = Gs_lib.F end
module K = Mk (struct end)
module M = K.F ()
