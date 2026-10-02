(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/gu_values.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/gu_values.cmo";
   all_modules = "lib/gu_values.cmo generative_no_abstract_result.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/gu_values.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/gu_values.cmo";
   all_modules = "lib/gu_values.cmx generative_no_abstract_result.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An application to () of a functor that the module bindings do not
   lead to a functor definition from chooses nothing when its result
   has no abstract type: a unit that applies a functor that applies its
   functor parameter, a component of the result of a functor
   application, that result itself, and a functor unpacked from a
   first-class module, each with such a result, is loaded for
   compile-time code. *)

let () = print_endline $(Expr.string (String.concat " " Gu_values.shown))
