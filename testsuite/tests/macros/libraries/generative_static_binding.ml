(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/choice.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/choice.cmo";
 all_modules = "lib/static_choice.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A unit whose static binding uses a unit generative at evaluation is
   refused when it is compiled, with a splice or without one: its
   compile-time part runs then.  This file is not compiled. *)
