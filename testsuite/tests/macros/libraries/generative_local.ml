(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   all_modules = "lib/local_unpack_static.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/local_unpack_static.cmo";
   all_modules = "lib/local_unpack_static.cmo generative_local.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   all_modules = "lib/local_unpack_static.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/local_unpack_static.cmo";
   all_modules = "lib/local_unpack_static.cmx generative_local.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A unit whose compile-time code unpacks a first-class module inside
   an expression chooses no representation: the module it binds is
   local to the expression. *)

let c = $(Local_unpack_static.width ())
let () = Printf.printf "%d\n" c
