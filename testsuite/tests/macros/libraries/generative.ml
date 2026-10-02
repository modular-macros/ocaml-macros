(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   all_modules = "lib/choice.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/choice.cmo";
   all_modules = "generative.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   all_modules = "lib/choice.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/choice.cmo";
   all_modules = "generative.ml";
   ocamlopt_byte_exit_status = "2";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A unit that chooses the representation of a type when it is
   initialized is not loaded for compile-time code: compile-time code
   would run an instance of its own, and the equation t = u that it
   learns from the proof of that instance may not hold of the
   program's, whose f would be applied to a v of another
   representation. *)

let r = $(match Choice.proof with
          | Some Choice.Refl -> << Choice.f Choice.v >>
          | None -> << 0 >>)
