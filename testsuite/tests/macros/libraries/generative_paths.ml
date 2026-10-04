(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -I-static lib";
 all_modules = "lib/rep.ml lib/gp_abstract_module_type.ml \
                lib/gp_alias_then_type.ml lib/gp_alias_then_value.ml \
                lib/gp_local_arguments.ml lib/gp_applications.ml \
                lib/gp_alias_hidden.mli lib/gp_alias_hidden.ml \
                lib/gp_alias_hidden_client.ml lib/gp_fixpoint_a.ml \
                lib/gp_fixpoint_b.ml lib/gp_fixpoint_c.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo";
 all_modules = "lib/gp_spliced_recursive.ml lib/gp_spliced_choosing.ml";
 ocamlc.byte;
 all_modules = "generative_paths.ml";
 flags = "-I lib -I-static lib -static-use lib/gp_abstract_module_type.cmo";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gp_alias_then_type.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gp_local_arguments.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gp_alias_hidden.cmo \
          -static-use lib/gp_alias_hidden_client.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/gp_fixpoint_a.cmo \
          -static-use lib/gp_fixpoint_b.cmo \
          -static-use lib/gp_fixpoint_c.cmo";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo \
          -static-use lib/gp_spliced_choosing.cmo";
 ocamlc.byte;
 ocamlc_byte_exit_status = "0";
 flags = "-I lib -I-static lib -static-use lib/gp_alias_then_value.cmo \
          -static-use lib/gp_applications.cmo \
          -static-use lib/gp_alias_hidden.cmo \
          -static-use lib/gp_fixpoint_a.cmo -static-use lib/gp_fixpoint_b.cmo \
          -static-use lib/rep.cmo -static-use lib/gp_spliced_recursive.cmo";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Which units choose the representation of a type when they are
   initialized, and so cannot be loaded for compile-time code.  Refused:
   an unpack at a signature that has a submodule of abstract module type,
   or an alias submodule and an abstract type; applications of a functor
   whose body unpacks, to modules of the unit; a client that applies such
   a functor through an alias that an interface hides; a client that
   applies a functor of another unit whose body applies such a functor;
   a unit that unpacks a value and also unpacks a splice.  Accepted: an
   unpack at a signature with an alias submodule and values only;
   applications that unpack nothing; the units that only define such
   functors; a splice whose code denotes one module, beside recursive
   modules. *)

let size = $(Expr.int 0)
