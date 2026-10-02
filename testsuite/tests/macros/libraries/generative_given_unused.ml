(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib";
 all_modules = "lib/choice.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/choice.cmo";
 all_modules = "generative_given_unused.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A file given to -static-use as an object is loaded whole, whether or
   not compile-time code uses its unit: a unit generative at evaluation
   given so is refused, though nothing requires it. *)

let n = $(Expr.int 1)
