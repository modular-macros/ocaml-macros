(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -I-static lib";
 all_modules = "lib/gh_lib.ml lib/gu_parameter.ml lib/gu_result.ml \
                lib/gu_twice.ml lib/gu_unpacked.ml lib/gu_exported.ml \
                lib/gu_exported_client.ml";
 ocamlc.byte;
 all_modules = "generative_unknown_functors.ml";
 flags = "-I lib -I-static lib -static-use lib/gh_lib.cmo \
          -static-use lib/gu_parameter.cmo";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gh_lib.cmo \
          -static-use lib/gu_result.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gh_lib.cmo \
          -static-use lib/gu_twice.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gh_lib.cmo \
          -static-use lib/gu_unpacked.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gh_lib.cmo \
          -static-use lib/gu_exported.cmo \
          -static-use lib/gu_exported_client.cmo";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* An application to () of a functor that the module bindings do not
   lead to a functor definition from, because the way goes through a
   functor parameter, the result of a functor application or a
   first-class module, counts as choosing the representation of a type
   when its result has an abstract type, whatever the functor is.
   Refused, each with a functor whose body only seals a type: a unit
   that applies a functor that applies its functor parameter; that
   applies a component of the result of a functor application, or that
   result itself; that applies a functor unpacked from a first-class
   module; and a unit that applies a functor that another unit exports
   from the result of a functor application. *)

let size = $(Expr.int 0)
