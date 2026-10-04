(* An alias of a functor whose body unpacks a first-class module, which
   the interface does not show as an alias *)
module type S = sig type t end
let p = (module struct type t = int end : S)
module F () = struct include (val p : S) end
module G = F
