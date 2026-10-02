(* A curried functor whose innermost body unpacks a first-class module:
   the body runs at the last application. *)
module Mk (X : sig module type T = sig type t end val m : (module T) end) () =
struct
  module M = (val X.m : X.T)
end
