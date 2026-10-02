(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -for-pack P";
 all_modules = "lib/pm1.ml lib/pm2.ml";
 ocamlc.byte;
 all_modules = "lib/pm1.cmo lib/pm2.cmo";
 program = "lib/p.cmo";
 compile_only = "false";
 flags = "-pack";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/p.cmo";
 all_modules = "generative_pack.ml";
 compile_only = "true";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A packed unit whose member applies a functor of another member, whose
   body unpacks a first-class module, is generative as the member is;
   the functor is named by its path in the packed unit. *)

let size = $(Expr.int P.Pm2.size)
