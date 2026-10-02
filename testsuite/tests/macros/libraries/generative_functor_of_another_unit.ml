(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -I-static lib";
 all_modules = "lib/gp_fixpoint_a.ml lib/gq_constrained.ml \
                lib/gq_hidden.mli lib/gq_hidden.ml lib/gq_hidden_client.ml";
 ocamlc.byte;
 all_modules = "generative_functor_of_another_unit.ml";
 flags = "-I lib -I-static lib -static-use lib/gp_fixpoint_a.cmo \
          -static-use lib/gq_constrained.cmo";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gp_fixpoint_a.cmo \
          -static-use lib/gq_hidden.cmo \
          -static-use lib/gq_hidden_client.cmo";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A unit that applies, at the top level of its structure, a functor of
   another unit whose body unpacks a first-class module chooses the
   representation of a type when it is initialized, and cannot be
   loaded for compile-time code: also when it reaches the functor
   through a binding under a signature, or through a third unit whose
   interface does not show the alias. *)

let size = $(Expr.int 0)
