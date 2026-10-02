(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-g";
   all_modules = "lib/cut_used.ml lib/cut_unused.ml lib/cut_none.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/cut_used.cmo lib/cut_unused.cmo";
   program = "lib/cut.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   all_modules = "lib/cut_none.cmo";
   program = "lib/cut_none.cma";
   ocamlc.byte;
   flags = "-I-static lib -static-use lib/cut.cma";
   flags += " -static-use lib/cut_none.cma";
   all_modules = "static_use_cut.ml";
   program = "${test_build_directory}/static_use_cut.byte";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-g";
   all_modules = "lib/cut_used.ml lib/cut_unused.ml lib/cut_none.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/cut_used.cmo lib/cut_unused.cmo";
   program = "lib/cut.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   all_modules = "lib/cut_none.cmo";
   program = "lib/cut_none.cma";
   ocamlc.byte;
   flags = "-I-static lib -static-use lib/cut.cma";
   flags += " -static-use lib/cut_none.cma";
   all_modules = "static_use_cut.ml";
   program = "${test_build_directory}/static_use_cut.opt";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* Compile-time code that uses one member of an archive compiled with
   debugging information loads that member alone, and an archive of
   which it uses nothing is not loaded: the members left out would fail
   if they were initialized. *)

let n = $(Expr.int (Cut_used.n + 1))
let () = print_int n; print_newline ()
