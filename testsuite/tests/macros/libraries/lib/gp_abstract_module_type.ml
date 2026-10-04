(* An unpack at a signature whose submodule has an abstract module type,
   which may hide an abstract type *)
module type S = sig module type T module M : T end
let p = (module struct module type T = sig end module M = struct end end : S)
module X = (val p : S)
