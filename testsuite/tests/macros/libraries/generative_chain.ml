(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/choice.ml lib/via.ml lib/via2.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/choice.cmo -static-use lib/via.cmo -static-use lib/via2.cmo";
 all_modules = "generative_chain.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The chain of requirements that reaches the unit is named. *)

let m = $(Expr.int Via2.m)
