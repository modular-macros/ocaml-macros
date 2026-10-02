(* Applying the functor at the top level of the structure chooses the
   representation of M.t when the unit is initialized. *)
module M = Pm1.F ()
let shown = M.show M.v
let size = 1
