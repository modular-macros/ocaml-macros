(* Harmless functors, of the unit and of another unit, bound under a
   signature and applied *)
module H () = (struct type t = int let v = 2 let show = string_of_int end
               : Gh_lib.S)
module G = (H : functor () -> Gh_lib.S)
module G' = (Gh_lib.H : functor () -> Gh_lib.S)
module M = G ()
module M' = G' ()
let shown = M.show M.v ^ M'.show M'.v
