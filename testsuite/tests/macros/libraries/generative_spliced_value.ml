(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib -I-static lib";
 all_modules = "lib/rep.ml lib/beta_spliced_value.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo -static-use lib/beta_spliced_value.cmo";
 all_modules = "generative_spliced_value.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The code a splice builds for an unpack may read a value that its
   unit chose when it was initialized, which no mark of that unit
   records: the unit unpacking it is refused. *)

let s = $(Expr.string (Beta_spliced_value.show Beta_spliced_value.v))
