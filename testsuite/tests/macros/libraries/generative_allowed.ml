(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   all_modules = "lib/values_only.ml lib/datatypes.ml lib/local_unpack.ml lib/gen_functor.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/values_only.cmo -static-use lib/datatypes.cmo -static-use lib/local_unpack.cmo -static-use lib/gen_functor.cmo";
   all_modules = "lib/values_only.cmo lib/datatypes.cmo lib/local_unpack.cmo lib/gen_functor.cmo generative_allowed.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   all_modules = "lib/values_only.ml lib/datatypes.ml lib/local_unpack.ml lib/gen_functor.ml";
   ocamlc.byte;
   ocamlopt.byte;
   compile_only = "false";
   flags = "-I lib -I-static lib -static-use lib/values_only.cmo -static-use lib/datatypes.cmo -static-use lib/local_unpack.cmo -static-use lib/gen_functor.cmo";
   all_modules = "lib/values_only.cmx lib/datatypes.cmx lib/local_unpack.cmx lib/gen_functor.cmx generative_allowed.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* What a unit may do without choosing a representation when it is
   initialized: unpack a first-class module at a signature of values
   only, or of datatypes; unpack one inside an expression; define a
   functor whose body unpacks one, as long as the unit does not apply
   it. *)

let a = $(Expr.string Values_only.name)
let b = $(Expr.bool (Datatypes.v = Datatypes.A))
let c = $(Local_unpack.width ())
let d = $(Gen_functor.zero ())
let () = Printf.printf "%s %b %d %d %s\n" a b c d Local_unpack.w
