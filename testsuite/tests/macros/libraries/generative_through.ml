(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/choice.ml lib/via.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/choice.cmo -static-use lib/via.cmo";
 all_modules = "generative_through.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The requirement is followed through the units the compile-time part
   requires: a unit built on a generative unit may hand out its values. *)

let n = $(Expr.int Via.n)
