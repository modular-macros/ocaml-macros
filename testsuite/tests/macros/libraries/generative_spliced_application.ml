(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib -I-static lib";
 all_modules = "lib/rep.ml lib/rep_mod.ml lib/beta_app.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo";
 flags += " -static-use lib/rep_mod.cmo -static-use lib/beta_app.cmo";
 all_modules = "generative_spliced_application.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The code a splice builds for an unpack may take the module from the
   result of a functor application, which may choose: the unit unpacking
   it is refused. *)

let s = $(Expr.string (Beta_app.show Beta_app.v))
