(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/app_argument.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/app_argument.cmo";
   all_modules = "lib/app_argument.cmo application_in_functor_argument.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/app_argument.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/app_argument.cmo";
   all_modules = "lib/app_argument.cmx application_in_functor_argument.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The compile-time code of a unit uses a static binding of a unit that
   applies a template in the structure it gives to a functor. *)

let () = Printf.printf "%d\n" ($(Expr.int App_argument.k) + App_argument.X.y)
