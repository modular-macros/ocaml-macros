(* The body of the functor G applies a functor of another member, whose
   body unpacks a first-class module.  At the top level, a functor of
   another unit is applied. *)
module G () = struct module X = Pm1.F () let shown = X.show X.v end
module S = Set.Make (Int)
let size : Pk_intf.t = S.cardinal (S.of_list [1; 2; 3])
