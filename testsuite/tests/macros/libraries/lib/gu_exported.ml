(* A functor in the result of a functor application, exported *)
module Mk (X : sig end) : sig module F : functor () -> Gh_lib.S end =
  struct module F = Gh_lib.H end
module K = Mk (struct end)
