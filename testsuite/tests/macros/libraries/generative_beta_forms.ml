(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/rep_mod.ml lib/beta_let.ml lib/beta_seq.ml";
   all_modules += " lib/beta_mod.ml";
   compile_only = "true";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo";
   flags += " -static-use lib/rep_mod.cmo -static-use lib/beta_let.cmo";
   flags += " -static-use lib/beta_seq.cmo -static-use lib/beta_mod.cmo";
   all_modules = "generative_beta_forms.ml";
   compile_only = "false";
   program = "${test_build_directory}/generative_beta_forms.exe";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/rep_mod.ml lib/beta_let.ml lib/beta_seq.ml";
   all_modules += " lib/beta_mod.ml";
   compile_only = "true";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo";
   flags += " -static-use lib/rep_mod.cmo -static-use lib/beta_let.cmo";
   flags += " -static-use lib/beta_seq.cmo -static-use lib/beta_mod.cmo";
   all_modules = "generative_beta_forms.ml";
   compile_only = "false";
   program = "${test_build_directory}/generative_beta_forms.exe";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An unpack of a splice at the top level of a unit chooses nothing when
   the code the splice builds denotes one module: a module path bound to
   a name, a module path after other evaluations, or a structure whose
   module components are module paths.  The units are usable by
   compile-time code. *)

let line = $(Expr.string (String.concat " "
  [ Beta_let.show Beta_let.v;
    Beta_seq.show Beta_seq.v;
    Beta_mod.show Beta_mod.v;
    Beta_mod.N.show Beta_mod.N.v ]))
let () = print_endline line
