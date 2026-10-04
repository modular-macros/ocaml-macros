(* TEST
 flags = "-dtypedtree -dno-unique-ids -stop-after typing";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The typed tree tells templates from functors, in module types,
   definitions and applications, with a named parameter or a unit one,
   and generators and static bindings from other values *)

module type S = $(X : sig end) -> sig end
module type U = functor () -> sig end
module T $(X : sig end) = struct end
module F (X : sig end) = struct end
module H $() = struct end
module G () = struct end
module A = struct end
module M1 = T$(A)
module M2 = F(A)
module M3 = G ()
module M4 = H$()
$let[..] scaled x = << $x * 2 >>
$let depth = 2
