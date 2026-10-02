(* A functor of another unit whose body unpacks a first-class module,
   named by an alias in the result of a functor *)
module Mk (X : sig end) = struct module F = Gs_lib.F end
module K = Mk (struct end)
module M = K.F ()
