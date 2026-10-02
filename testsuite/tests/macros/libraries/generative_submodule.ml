(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/subfun.ml lib/usesub.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/subfun.cmo -static-use lib/usesub.cmo";
 all_modules = "generative_submodule.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A functor that a submodule defines is marked as one at the top level
   is, and named by its path: a unit applying it is refused. *)

let size = $(Expr.int Usesub.size)
