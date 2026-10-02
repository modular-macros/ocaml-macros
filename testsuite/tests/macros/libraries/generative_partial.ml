(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/half_applied.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/half_applied.cmo";
 all_modules = "generative_partial.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* An application of a curried functor to its first argument alone marks
   the unit, though the body that unpacks does not run: the mark of a
   functor does not say how many applications precede the effect, and
   the first application counts as running the innermost body
   (a limitation, which this test pins). *)

let size = $(Expr.int Half_applied.marker)
