(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 all_modules = "lib/subfun_self.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/subfun_self.cmo";
 all_modules = "generative_own.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A unit applying, at the top level of its structure, a functor of its
   own whose body unpacks a first-class module is refused as if it
   unpacked one itself. *)

let size = $(Expr.int Subfun_self.size)
