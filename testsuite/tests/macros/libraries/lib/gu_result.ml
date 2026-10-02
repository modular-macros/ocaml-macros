(* A component of the result of a functor application, applied to ():
   its result has an abstract type *)
module Mk (X : sig end) : sig module F : functor () -> Gh_lib.S end =
  struct module F = Gh_lib.H end
module K = Mk (struct end)
module M = K.F ()
