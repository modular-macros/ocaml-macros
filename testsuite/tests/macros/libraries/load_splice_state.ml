(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_splice_state.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/loaded_splice_state.cmo";
   all_modules = "lib/loaded_splice_state.cmo load_splice_state.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/loaded_splice_state.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/loaded_splice_state.cmo";
   all_modules = "lib/loaded_splice_state.cmx load_splice_state.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A static binding that reads a mutable value of compile-time code
   which a splice changes.  The splice, in the body of a template
   applied before the binding, runs after the static bindings of its
   unit, and only when that unit is compiled: the static binding has
   the same value in its unit's compilation and in that of a unit
   whose compile-time code uses it. *)

let () =
  Printf.printf "%d %d\n"
    Loaded_splice_state.z $(Expr.int Loaded_splice_state.y)
