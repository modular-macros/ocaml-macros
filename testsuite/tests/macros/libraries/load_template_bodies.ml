(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_template_bodies.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_template_bodies.cmo";
   all_modules = "load_template_bodies.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_template_bodies.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_template_bodies.cmo";
   all_modules = "load_template_bodies.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The static bindings of the body of a template, and of a template
   that it applies, run at each application, in declaration order with
   the other static bindings of the unit: when the unit is compiled, and
   again when this unit, whose compile-time code uses it, is. *)

let k = $(Expr.int Loaded_template_bodies.k)
