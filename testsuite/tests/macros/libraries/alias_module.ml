(* TEST
 readonly_files = "alias_lib_one.ml.in alias_lib_two.ml.in \
                   alias_lib__B.ml alias_lib__C.ml";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   src = "alias_lib_one.ml.in";
   dst = "alias_lib.ml";
   copy;
   flags = "-no-alias-deps -w -49 -macros-object always";
   all_modules = "alias_lib.ml";
   ocamlc.byte;
   flags = "-open Alias_lib -macros-object always";
   all_modules = "alias_lib__B.ml";
   ocamlc.byte;
   src = "alias_lib_two.ml.in";
   copy;
   flags = "-no-alias-deps -w -49 -macros-object always";
   all_modules = "alias_lib.ml";
   ocamlc.byte;
   flags = "-open Alias_lib -macros-object always";
   all_modules = "alias_lib__B.ml alias_lib__C.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I-static . -static-use alias_lib__B.cmo \
            -static-use alias_lib__C.cmo";
   all_modules = "alias_lib.cmo alias_lib__B.cmo alias_lib__C.cmo \
                  alias_module.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   src = "alias_lib_one.ml.in";
   dst = "alias_lib.ml";
   copy;
   flags = "-no-alias-deps -w -49 -macros-object always";
   all_modules = "alias_lib.ml";
   ocamlopt.byte;
   flags = "-open Alias_lib -macros-object always";
   all_modules = "alias_lib__B.ml";
   ocamlopt.byte;
   src = "alias_lib_two.ml.in";
   copy;
   flags = "-no-alias-deps -w -49 -macros-object always";
   all_modules = "alias_lib.ml";
   ocamlopt.byte;
   flags = "-open Alias_lib -macros-object always";
   all_modules = "alias_lib__B.ml alias_lib__C.ml";
   ocamlopt.byte;
   ocamlc.byte;
   compile_only = "false";
   flags = "-I-static . -static-use alias_lib__B.cmo \
            -static-use alias_lib__C.cmo";
   all_modules = "alias_lib.cmx alias_lib__B.cmx alias_lib__C.cmx \
                  alias_module.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An alias module is compiled before its members and again when a
   member is added, as a build system compiles it: its compilation
   reads no member's interface, whether or not the file is there, and
   writes a compile-time object all the same.  What compile-time code
   names through an alias is reached at its target. *)

let x =
  $(Alias_lib.B.gen ()) + $(Expr.int Alias_lib.B.k) + Alias_lib.B.v
  + $(Alias_lib.C.gen ())

let () = print_int x; print_newline ()
