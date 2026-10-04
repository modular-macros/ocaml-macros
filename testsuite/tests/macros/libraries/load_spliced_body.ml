(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_spliced_body.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/loaded_spliced_body.cmo";
   all_modules = "lib/loaded_spliced_body.cmo load_spliced_body.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_spliced_body.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/loaded_spliced_body.cmo";
   all_modules = "lib/loaded_spliced_body.cmx load_spliced_body.ml";
   ocamlopt.byte;
   compiler_reference = "${test_source_directory}/load_spliced_body.opt.reference";
   check-ocamlopt.byte-output;
   run;
   check-program-output;
 }
*)

(* A splice in the body of a template builds code of the instance: it
   runs after the static bindings, when the unit that applies the
   template is compiled, and not when a unit whose compile-time code
   uses that unit is.  The static bindings of the body run both times. *)

let () =
  Printf.printf "%d\n"
    ($(Expr.int Loaded_spliced_body.k) + Loaded_spliced_body.total)
