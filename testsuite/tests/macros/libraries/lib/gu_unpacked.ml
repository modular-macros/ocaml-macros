(* A functor unpacked from a first-class module, applied to (): its
   result has an abstract type *)
module type FT = functor () -> Gh_lib.S
let f = (module Gh_lib.H : FT)
module G = (val f : FT)
module M = G ()
