(* A curried functor whose innermost body unpacks a first-class module,
   applied to its first argument only: the innermost body does not
   run. *)
module type S = sig type t end
let package = (module struct type t = int end : S)
module F () () = struct
  module M = (val package : S)
end
module Partial = F ()
let marker = 42
