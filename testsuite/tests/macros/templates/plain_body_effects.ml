(* TEST
 readonly_files = "plain_body_effects_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "plain_body_effects_lib.ml \
     plain_body_effects.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "plain_body_effects_lib.ml \
     plain_body_effects.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

open Plain_body_effects_lib
(* A unit that loads the compile-time part of the library runs the
   component of [Mixed] alone: the components of [Pure] ran where the
   library was compiled. *)
let loaded = $(Expr.int !Plain_body_effects_lib.count)
let () = Printf.printf "%d %d %d %d %d %d %d %d %d\n"
  A.First.serial A.M.captured shared A.serial total B.M.captured
  A.M.value B.M.value loaded
