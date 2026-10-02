(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/choice.ml lib/values_only.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/choice.cmo lib/values_only.cmo";
   program = "lib/gen.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/gen.cma";
   all_modules = "lib/values_only.cmo generative_unrequired.ml";
   program = "${test_build_directory}/generative_unrequired.byte";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/choice.ml lib/values_only.ml";
   compile_only = "true";
   ocamlc.byte;
   ocamlopt.byte;
   all_modules = "lib/choice.cmo lib/values_only.cmo";
   program = "lib/gen.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/gen.cma";
   all_modules = "lib/values_only.cmx generative_unrequired.ml";
   program = "${test_build_directory}/generative_unrequired.opt";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An archive holding a unit that chooses the representation of a type
   when it is initialized may be given to -static-use: as a link takes
   from an archive the members required, the compile-time code loads
   those that its static program requires, and the unit is refused
   only if it is among them. *)

let a = $(Expr.string Values_only.name)
let () = print_endline a
