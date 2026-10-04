(* TEST
 toplevel;
*)

(* Compile-time code of a phrase may name a module that has no values:
   one of an earlier phrase, a member of a module that has compile-time
   components, a member of the result of a template application bound
   in the same phrase.  It may pack such a module at a signature that
   reorders its submodules, and name a submodule of the unpacked
   package. *)

module type S = sig type t end;;
module type E = sig end;;
module M = struct
  module A = struct $let k = 1 end
  module B = struct module C = struct type t = int end end
end;;
$let q = (module M.B.C : S);;
let r = $(ignore q; << 2 >>);;
module M2 = struct module A = struct end module B = struct end end;;
module type S2 = sig module B : sig end module A : sig end end;;
$let p2 = (module M2 : S2);;
$let u = let module N = (val p2 : S2) in let _ = (module N.B : E) in 3;;
let r2 = $(Expr.int u);;
module T $(P : sig end) = struct
  module A = struct type t = int end
  let x = 1
end
module R = T$(struct end)
$let p = (module R.A : S);;
let r3 = $(ignore p; << R.x >>);;
