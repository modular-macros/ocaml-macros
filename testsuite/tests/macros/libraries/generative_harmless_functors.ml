(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/gp_fixpoint_a.ml lib/gh_lib.ml lib/gh_reexport.mli \
                  lib/gh_reexport.ml lib/gh_constrained.ml lib/gh_structure.ml \
                  lib/gh_client.ml lib/gh_argument.ml lib/gh_alias.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/gp_fixpoint_a.cmo \
            -static-use lib/gh_lib.cmo -static-use lib/gh_reexport.cmo \
            -static-use lib/gh_constrained.cmo -static-use lib/gh_structure.cmo \
            -static-use lib/gh_client.cmo -static-use lib/gh_argument.cmo \
            -static-use lib/gh_alias.cmo";
   all_modules = "lib/gp_fixpoint_a.cmo lib/gh_lib.cmo lib/gh_reexport.cmo \
                  lib/gh_constrained.cmo lib/gh_structure.cmo lib/gh_client.cmo \
                  lib/gh_argument.cmo lib/gh_alias.cmo \
                  generative_harmless_functors.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   flags = "-I lib";
   all_modules = "lib/gp_fixpoint_a.ml lib/gh_lib.ml lib/gh_reexport.mli \
                  lib/gh_reexport.ml lib/gh_constrained.ml lib/gh_structure.ml \
                  lib/gh_client.ml lib/gh_argument.ml lib/gh_alias.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/gp_fixpoint_a.cmo \
            -static-use lib/gh_lib.cmo -static-use lib/gh_reexport.cmo \
            -static-use lib/gh_constrained.cmo -static-use lib/gh_structure.cmo \
            -static-use lib/gh_client.cmo -static-use lib/gh_argument.cmo \
            -static-use lib/gh_alias.cmo";
   all_modules = "lib/gp_fixpoint_a.cmx lib/gh_lib.cmx lib/gh_reexport.cmx \
                  lib/gh_constrained.cmx lib/gh_structure.cmx lib/gh_client.cmx \
                  lib/gh_argument.cmx lib/gh_alias.cmx \
                  generative_harmless_functors.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An application of a generative functor whose body only seals a type
   chooses no representation when the unit is initialized, whatever
   signatures the way to the functor goes through: units that apply one
   bound under a signature, in a structure under a signature, or
   re-exported by another unit behind an interface, or named by an alias
   in the result of an application, are loaded for compile-time code.  So is a unit that passes a functor whose body
   unpacks a first-class module to a functor that does not apply it. *)

let () =
  print_endline
    (String.concat " "
       [$(Expr.string Gh_constrained.shown); $(Expr.string Gh_structure.shown);
        $(Expr.string Gh_client.shown); $(Expr.string Gh_argument.shown);
        $(Expr.string Gh_alias.shown)])
