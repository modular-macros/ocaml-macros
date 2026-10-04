(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_order.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_order.cmo";
   all_modules = "load_order.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_order.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_order.cmo";
   all_modules = "load_order.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The static bindings of a unit, and those of the bodies of the
   templates that it applies, run in declaration order: when the unit
   is compiled, and again, in the same order, when this unit, whose
   compile-time code uses it, is. *)

let k = $(Expr.int Loaded_order.k)
