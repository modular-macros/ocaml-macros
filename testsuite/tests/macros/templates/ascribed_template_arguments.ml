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

module T $(P : sig val a : int $val k : int end) =
  struct let answer = P.a $let k = P.k end
module U = (T : $(P : sig val b : int val a : int $val k : int end) ->
                  sig val answer : int $val k : int end)
module A = struct let b = 17 let a = 42 $let k = 3 end
module R = U$(A)

module Pure $(P : sig val a : int end) = struct let answer = P.a end
module Wide = (Pure : $(P : sig val b : int val a : int end) ->
                      sig val answer : int end)
module B = struct let b = 17 let a = 42 end
module S = Wide$(B)

(* Each partial application retains the argument of that level. *)
module Curried $(P : sig val a : int $val k : int end)
               $(Q : sig val a : int end) =
  struct let first = P.a let second = Q.a $let k = P.k end
module C = (Curried :
  $(P : sig val b : int val a : int $val k : int end) ->
  $(Q : sig val b : int val a : int end) ->
  sig $val k : int val second : int val first : int end)
module Partial = C$(A)
module D = struct let b = 19 let a = 5 end
module Both = Partial$(D)

(* A second ascription composes both incoming parameter views. *)
module Double = ((T :
  $(P : sig val b : int val a : int $val k : int end) ->
  sig $val k : int val answer : int end) :
  $(P : sig $val k : int val a : int val b : int end) ->
  sig val answer : int $val k : int end)
module Twice = Double$(A)

(* The two argument coercions materialize distinct aliases from the
   scope of the ascription, after the template has escaped that scope. *)
module Make (X : sig val v : int end) = struct
  module K = struct let v = X.v end
  module L = struct let v = X.v + 1 end
  module F $(P : sig module M : sig val v : int end end)
           $(Q : sig module M : sig val v : int end end) =
    struct let p = P.M.v let q = Q.M.v end
  module G = (F : $(P : sig module M = K end) ->
                  $(Q : sig module M = L end) ->
                  sig val q : int val p : int end)
end
module K = struct let v = 29 end
module WithAlias = Make(K)
module Left = struct module M = WithAlias.K end
module Right = struct module M = WithAlias.L end
module AliasPartial = WithAlias.G$(Left)
module AliasResult = AliasPartial$(Right)

(* The static coercion skips a nested run-time-only module. *)
module Nested $(P : sig module N : sig val a : int end $val k : int end) =
  struct let answer = P.N.a $let k = P.k end
module NestedView = (Nested :
  $(P : sig $val k : int module N : sig val b : int val a : int end end) ->
  sig val answer : int $val k : int end)
module NA = struct $let k = 13 module N = D end
module NR = NestedView$(NA)

let () =
  Printf.printf "%d %d\n" R.answer $(Expr.int R.k);
  Printf.printf "%d\n" S.answer;
  Printf.printf "%d %d %d\n" Both.first Both.second $(Expr.int Both.k);
  Printf.printf "%d %d\n" Twice.answer $(Expr.int Twice.k);
  Printf.printf "%d %d\n" AliasResult.p AliasResult.q;
  Printf.printf "%d %d\n" NR.answer $(Expr.int NR.k)
