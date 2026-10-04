(* A signature of representations with a module component, and a functor
   that makes a module of a representation. *)
module type S2 = sig
  type t
  val v : t
  val show : t -> string
  module N : Rep.S
end
module F (X : Rep.S) = struct module N = X end
