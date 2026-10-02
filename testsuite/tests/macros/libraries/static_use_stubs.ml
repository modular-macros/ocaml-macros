(* TEST
 shared-libraries;
 subdirectories = "lib";
 ld_library_path += "${ocamlsrcdir}/otherlibs/unix";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "lib/pure.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/pure.cmo";
   program = "lib/pure.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I ${ocamlsrcdir}/otherlibs/unix -I lib -I-static lib -static-use unix.cma -static-use lib/pure.cma";
   all_modules = "static_use_stubs.ml";
   program = "${test_build_directory}/static_use_stubs.byte";
   compile_only = "true";
   ocamlc.byte;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "lib/pure.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/pure.cmo";
   program = "lib/pure.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I ${ocamlsrcdir}/otherlibs/unix -I lib -I-static lib -static-use unix.cma -static-use lib/pure.cma";
   all_modules = "static_use_stubs.ml";
   program = "${test_build_directory}/static_use_stubs.opt";
   compile_only = "true";
   ocamlopt.byte;
 }
*)

(* A primitive that a unit declares is implemented by the C stubs of
   another archive given to -static-use, of which no member is
   required: the archive contributes the libraries of its stubs to the
   load of the compile-time code, as it does to a link. *)

let positive = $(Expr.bool (Pure.positive ()))
