(* A harmless functor that another unit re-exports behind an
   interface, applied *)
module M = Gh_reexport.G ()
let shown = M.show M.v
