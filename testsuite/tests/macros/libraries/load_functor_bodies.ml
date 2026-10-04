(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_functor_bodies.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_functor_bodies.cmo";
   all_modules = "load_functor_bodies.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_functor_bodies.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/loaded_functor_bodies.cmo";
   all_modules = "load_functor_bodies.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The static bindings of a template's body run where the template is
   applied in the body of a functor, once, where the functor is defined,
   in declaration order with the other static bindings of the unit:
   when the unit is compiled, and again when this unit, whose
   compile-time code uses it, is. *)

let k = $(Expr.int Loaded_functor_bodies.k)
