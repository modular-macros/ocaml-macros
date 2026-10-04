(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/load_applications.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/load_applications.cmo";
   all_modules = "load_runs_applications.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/load_applications.ml";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/load_applications.cmo";
   all_modules = "load_runs_applications.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The static bindings of a template's body run where the template is
   applied, each time the unit that applies it is loaded for compile-time
   code as when that unit is compiled, wherever the application stands
   and whatever its result holds: here once when the unit of the library
   is compiled and once when this unit, whose compile-time code uses it,
   is. *)

let k = $(Expr.int Load_applications.k)
