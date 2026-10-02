(* A functor that applies its functor parameter to (), applied: the
   parameter's result has an abstract type *)
module App (X : functor () -> Gh_lib.S) () = X ()
module M = App (Gh_lib.H) ()
