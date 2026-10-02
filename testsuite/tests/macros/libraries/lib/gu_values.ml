(* The same applications, with results that have no abstract type *)
module type V = sig val v : int end
module App (X : functor () -> V) () = X ()
module M1 = App (functor () -> struct let v = 1 end) ()
module Mk (X : sig end) : sig module F : functor () -> V end =
  struct module F () = struct let v = 2 end end
module K = Mk (struct end)
module M2 = K.F ()
module F () () = struct let v = 3 end
module M3 = F () ()
module type FT = functor () -> V
let f = (module functor () -> struct let v = 4 end : FT)
module G = (val f : FT)
module M4 = G ()
let shown = List.map string_of_int [M1.v; M2.v; M3.v; M4.v]
