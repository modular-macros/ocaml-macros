(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/choice.ml lib/leak_via.ml lib/leak_mid.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/choice.cmo lib/leak_via.cmo lib/leak_mid.cmo";
   program = "lib/leak.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/leak.cma";
   all_modules = "lib/leak.cma generative_archive.ml";
   program = "${test_build_directory}/generative_archive.byte";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/choice.ml lib/leak_via.ml lib/leak_mid.ml";
   compile_only = "true";
   ocamlc.byte;
   ocamlopt.byte;
   all_modules = "lib/choice.cmo lib/leak_via.cmo lib/leak_mid.cmo";
   program = "lib/leak.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   all_modules = "lib/choice.cmx lib/leak_via.cmx lib/leak_mid.cmx";
   program = "lib/leak.cmxa";
   ocamlopt.byte;
   flags = "-I lib -I-static lib -static-use lib/leak.cma";
   all_modules = "lib/leak.cmxa generative_archive.ml";
   program = "${test_build_directory}/generative_archive.opt";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A member of an archive that nothing requires is not loaded, whatever
   its initialization would do: Leak_mid, which would store the witness
   of Choice in a cell of Leak_via, a unit of the types of Choice and
   none of its values, is left out, and the cell is empty. *)

let n = $(match !Leak_via.cell with
          | Some Choice.Refl -> << Choice.f Choice.v >>
          | None -> << 0 >>)
let () = print_int n; print_newline ()
