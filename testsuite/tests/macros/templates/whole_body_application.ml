(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An application of a template may be the whole body of a template, and
   the whole body of a functor defined in a template body, as it may be
   an item of the body.  The result keeps the coercion of the ascription
   around it and its compile-time components.  The applied template's
   static bindings and splices run once per application of the enclosing
   template, and its run-time part once per instance: per application of
   the template, and per application of the functor.  The same holds
   when the application is an operand of a plain application there, when
   a functor whose body is an application is the operand, and for a
   functor in the shared block of a mixed functor in a template body. *)

$let counter = ref 0

module type S = sig
  val v : int
  val r : int ref
  $val[..] g : unit -> int expr
end

module F $(X : sig val base : int end) = struct
  $let stamp = incr counter; !counter
  let v = X.base + $(Expr.int stamp)
  let r = ref v
  let hidden = 0
  $let[..] g () = << v * 10 >>
end

(* The whole body of a template, bare and ascribed. *)
module T0 $(X : sig val base : int end) = F$(X)
module T $(X : sig val base : int end) : S = F$(X)
module A0 = T0$(struct let base = 100 end)
module A = T$(struct let base = 200 end)
module B = T$(struct let base = 300 end)

(* The control: the same through an include. *)
module I $(X : sig val base : int end) : S = struct include F$(X) end
module C = I$(struct let base = 400 end)

(* The whole body of a functor in a template body: F's compile-time part
   runs at the application of U, its run-time part at each application
   of G. *)
module U $(X : sig val base : int end) = struct
  module G () : S = F$(X)
end
module D = U$(struct let base = 500 end)
module D1 = D.G ()
module D2 = D.G ()

let () = incr A.r; incr D2.r
let () =
  Printf.printf "%d %d %d | %d %d %d | %d %d | %d %d %d\n"
    A0.v $(A0.g ()) A0.hidden
    A.v !(A.r) $(A.g ())
    B.v !(B.r)
    C.v !(C.r) $(C.g ());
  Printf.printf "%d %d %d | %d %d %d\n"
    D1.v !(D1.r) $(D1.g ())
    D2.v !(D2.r) $(D2.g ())

(* An operand of a plain application, the application itself or a
   functor whose body it is; the plain application has no compile-time
   value, with a template application in it or not.  The functor's
   application is bound at the item that contains it, an include too,
   where its argument may be an earlier binding of the body with
   compile-time components. *)
module Id (X : sig val v : int end) = X
module Run (G : functor () -> sig val v : int end) = struct
  module M1 = G ()
  module M2 = G ()
  let v = M1.v + M2.v
end
module P $(X : sig val base : int end) = Id(F$(X))
module Q $(X : sig val base : int end) = Run(functor () -> F$(X))
module R $(X : sig val base : int end) = struct
  module M = Run(functor () -> F$(X))
  let v = M.v
end
module V $(X : sig val base : int end) = Id(struct let v = X.base end)
module H $(X : sig val v : int $val[..] h : unit -> int expr end) = struct
  let v = X.v + $(X.h ())
end
module W $(X : sig val base : int end) = struct
  module L = struct let v = X.base $let[..] h () = << 1 >> end
  include Run(functor () -> H$(L))
end
module PA = P$(struct let base = 600 end)
module QA = Q$(struct let base = 700 end)
module RA = R$(struct let base = 800 end)
module VA = V$(struct let base = 900 end)
module WA = W$(struct let base = 1000 end)
let () = Printf.printf "%d %d %d %d %d\n" PA.v QA.v RA.v VA.v WA.v

(* A functor in the shared block of a mixed functor in a template body:
   the application in its body is bound at the functor's item there, so
   that its argument may be a binding of the mixed functor's body with
   compile-time components. *)
module Mx $(X : sig val base : int end) = struct
  module MF () = struct
    module L = struct let v = X.base  $let[..] h () = << 3 >> end
    $let[..] k () = << 4 >>
    module G () = H$(L)
  end
end
module MxA = Mx$(struct let base = 1100 end)
module MxF = MxA.MF ()
module MxG = MxF.G ()
let () = Printf.printf "%d %d\n" MxG.v $(MxF.k ())
