(* The result of a functor application, applied to (): its result has
   an abstract type *)
module F () = Gh_lib.H
module M = F () ()
