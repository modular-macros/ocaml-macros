(* An unpack at a signature with an alias submodule and an abstract
   type *)
module type S = sig module L = Stdlib.List type t end
let p = (module struct module L = Stdlib.List type t = int end : S)
module X = (val p : S)
