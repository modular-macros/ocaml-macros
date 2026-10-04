module type S = sig type t end
val p : (module S)
module F : functor () -> S
module G : functor () -> S
