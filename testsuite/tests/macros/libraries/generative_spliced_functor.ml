(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib -I-static lib";
 all_modules = "lib/rep.ml lib/beta_spliced_functor.ml lib/beta_applies_spliced.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo -static-use lib/beta_spliced_functor.cmo -static-use lib/beta_applies_spliced.cmo";
 all_modules = "generative_spliced_functor.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* In the body of a functor an unpack of a splice is a choice, whatever
   the splice builds: a unit applying the functor is refused. *)

let size = $(Expr.int Beta_applies_spliced.size)
