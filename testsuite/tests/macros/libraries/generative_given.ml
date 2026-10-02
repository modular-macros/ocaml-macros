(* TEST
 subdirectories = "lib";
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
 flags = "-I lib";
 all_modules = "lib/leak_via.ml lib/leak_mid.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gen.cma -static-use lib/leak_via.cmo -static-use lib/leak_mid.cmo";
 all_modules = "generative_given.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A file given to -static-use as an object is loaded whole, as a link
   takes it: Leak_mid, which nothing requires, would run and store the
   witness of Choice in a cell of Leak_via, so the unit is refused. *)

let n = $(match !Leak_via.cell with
          | Some Choice.Refl -> << Choice.f Choice.v >>
          | None -> << 0 >>)
