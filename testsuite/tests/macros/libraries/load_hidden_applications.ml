(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_hidden_applications.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_hidden_applications.cmo";
   all_modules = "load_hidden_applications.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_hidden_applications.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_hidden_applications.cmo";
   all_modules = "load_hidden_applications.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The static bindings of a template's body run where the template is
   applied, whatever a signature hides, in declaration order with the
   other static bindings of the unit: when the unit is compiled, and
   again when this unit, whose compile-time code uses it, is. *)

let k = $(Expr.int Loaded_hidden_applications.k)
