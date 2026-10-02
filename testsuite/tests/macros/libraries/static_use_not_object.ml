(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib";
 all_modules = "lib/nob_static.ml lib/nob_a.ml lib/nob_b.ml";
 compile_only = "true";
 ocamlc.byte;
 all_modules = "lib/nob_a.cmo lib/nob_b.cmo";
 program = "lib/nob.cma";
 compile_only = "false";
 flags = "-a";
 ocamlc.byte;
 all_modules = "static_use_not_object.ml";
 compile_only = "true";
 ocamlc_byte_exit_status = "2";
 flags = "-I lib -I-static lib -static-use static_use_not_object.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/nob_a.cmi";
 ocamlc.byte;
 script = "cp lib/nob.cma lib/nob_static\$macros.cmo";
 script;
 flags = "-I lib -I-static lib";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A file given to -static-use must be a bytecode object or archive: a
   source file or an interface is refused.  So must the object that holds
   the compile-time definitions of a unit be a bytecode object: an
   archive in its place is refused. *)

let a = $(Expr.int Nob_static.n)
