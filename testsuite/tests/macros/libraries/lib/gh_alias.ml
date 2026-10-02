(* A harmless functor of another unit, named by an alias in the result
   of a functor *)
module Mk (X : sig end) = struct module F = Gh_lib.H end
module K = Mk (struct end)
module M = K.F ()
let shown = M.show M.v
