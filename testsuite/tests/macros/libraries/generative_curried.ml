(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/curried.ml lib/usecurried.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/curried.cmo -static-use lib/usecurried.cmo";
 all_modules = "generative_curried.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The body that an application of every parameter of a curried functor
   runs marks the functor. *)

let size = $(Expr.int Usecurried.size)
