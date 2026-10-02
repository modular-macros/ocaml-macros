(* A functor of the unit whose body unpacks a first-class module, in a
   structure under a signature *)
module type S = sig type t end
let p = (module struct type t = int end : S)
module F () = struct include (val p : S) end
module A = (struct module F = F end : sig module F : functor () -> S end)
module M = A.F ()
