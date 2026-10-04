(* An unpack at a signature with an alias submodule and a value: no
   type is chosen *)
module type S = sig module L = Stdlib.List val x : int end
let p = (module struct module L = Stdlib.List let x = 1 end : S)
module X = (val p : S)
