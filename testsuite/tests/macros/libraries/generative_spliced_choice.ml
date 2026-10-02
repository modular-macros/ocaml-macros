(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib -I-static lib";
 all_modules = "lib/rep.ml lib/beta_spliced_choice.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo -static-use lib/beta_spliced_choice.cmo";
 all_modules = "generative_spliced_choice.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The code a splice builds for an unpack may choose when the unit is
   initialized, as a conditional does: the unit is refused, with a
   message that does not claim that it chooses. *)

let s = $(Expr.string (Beta_spliced_choice.show Beta_spliced_choice.v))
