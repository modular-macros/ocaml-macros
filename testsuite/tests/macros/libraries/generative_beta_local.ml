(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/beta_spliced_local.ml";
   compile_only = "true";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo -static-use lib/beta_spliced_local.cmo";
   all_modules = "lib/rep.cmo lib/beta_spliced_local.cmo generative_beta_local.ml";
   compile_only = "false";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/beta_spliced_local.ml";
   compile_only = "true";
   ocamlc.byte;
   ocamlopt.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo -static-use lib/beta_spliced_local.cmo";
   all_modules = "lib/rep.cmx lib/beta_spliced_local.cmx generative_beta_local.ml";
   compile_only = "false";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The code a splice builds for an unpack may name a module of the
   unit itself, which the hole reaches as the module's variable: the
   unit chooses nothing, and is usable by compile-time code. *)

let c = $(Expr.string (Beta_spliced_local.show Beta_spliced_local.v))
let () = print_endline c
