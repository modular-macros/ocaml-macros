(* TEST
 toplevel;
*)

(* A phrase that binds a module of aliases has no compile-time part, and
   a later phrase names the module in its own: as the argument of a
   template, and to apply what the aliases name. *)

module L $(P : sig end) = struct let w = 3 end;;
module A = struct module M = L end;;
module T $(P : sig end) = struct end;;
module R = T$(A);;
module E = struct end;;
module I = A.M$(E);;
I.w;;

module N = struct $let d = 1 end;;
module F (P : sig end) = struct module K = N end;;
module U $(P : sig end) = struct
  module X = F(E)
  let v = $(Expr.int X.K.d)
end;;
module V = U$(E);;
V.v;;

(* A module that includes another stores what it includes: its phrase
   has a compile-time part. *)

module O = struct module K = struct $let c = 5 end end;;
module C = struct include O end;;
$let s = C.K.c;;
