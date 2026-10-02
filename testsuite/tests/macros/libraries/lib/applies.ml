(* Applying the functor at the top level of the structure chooses the
   representation of M.t when the unit is initialized. *)
module M = Gen_functor.F ()
let shown = M.show M.v
let size = 1
