(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/gen_functor.ml lib/applies.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/gen_functor.cmo -static-use lib/applies.cmo";
 all_modules = "generative_functor.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A unit that applies, at the top level of its structure, a functor
   whose body unpacks a first-class module chooses a representation as
   if it unpacked one itself; the unit defining the functor does not. *)

let size = $(Expr.int Applies.size)
