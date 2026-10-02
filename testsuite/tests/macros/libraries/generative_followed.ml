(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -I-static lib";
 all_modules = "lib/gs_lib.ml lib/gs_within.ml lib/gs_sub.ml \
                lib/gs_result.ml lib/gs_body.ml lib/gs_alias.ml";
 ocamlc.byte;
 all_modules = "generative_followed.ml";
 flags = "-I lib -I-static lib -static-use lib/gs_within.cmo";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gs_lib.cmo \
          -static-use lib/gs_sub.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gs_lib.cmo \
          -static-use lib/gs_result.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gs_lib.cmo \
          -static-use lib/gs_body.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gs_lib.cmo \
          -static-use lib/gs_alias.cmo";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A unit that applies, at the top level of its structure, a functor
   whose body unpacks a first-class module chooses the representation of
   a type when it is initialized, and cannot be loaded for compile-time
   code, whatever signatures the way to the functor goes through.
   Refused: a functor of the unit in a structure under a signature; a
   functor of another unit in a submodule of that unit under a
   signature, and in the result of an application of a functor under a
   signature; a functor of the unit whose body applies a functor of
   another unit; a functor of another unit named by an alias in the
   result of an application. *)

let size = $(Expr.int 0)
