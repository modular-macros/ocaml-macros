(* Applications that unpack nothing: a generative functor applied twice,
   and an unpacked functor applied *)
module F () () = struct end
module X = F () ()
module type FT = functor (X : sig end) -> sig end
let f = (module functor (X : sig end) -> struct end : FT)
module Y = (val f : FT) (struct end)
