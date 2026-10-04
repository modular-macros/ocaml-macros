(* TEST
 subdirectories = "lib";
 readonly_files = "compile_time_requirements_object.ml \
                   compile_time_requirements_plain.ml";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/static_alias.ml lib/splice_alias.ml \
                  lib/splice_external.ml lib/quoted_external.ml lib/quoting.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/static_alias.cmo lib/splice_alias.cmo \
                  lib/splice_external.cmo";
   program = "lib/compile_time.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/compile_time.cma";
   all_modules = "lib/quoted_external.cmo lib/quoting.cmo \
                  compile_time_requirements_object.ml \
                  compile_time_requirements_plain.ml \
                  compile_time_requirements.ml";
   program = "${test_build_directory}/compile_time_requirements.byte";
   ocamlc.byte;
   check-ocamlc.byte-output;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib";
   all_modules = "lib/static_alias.ml lib/splice_alias.ml \
                  lib/splice_external.ml";
   compile_only = "true";
   ocamlc.byte;
   all_modules = "lib/static_alias.cmo lib/splice_alias.cmo \
                  lib/splice_external.cmo";
   program = "lib/compile_time.cma";
   compile_only = "false";
   flags = "-a";
   ocamlc.byte;
   flags = "-I lib";
   all_modules = "lib/quoted_external.ml lib/quoting.ml";
   compile_only = "true";
   ocamlopt.byte;
   flags = "-I lib -I-static lib -static-use lib/compile_time.cma";
   all_modules = "lib/quoted_external.cmx lib/quoting.cmx \
                  compile_time_requirements_object.ml \
                  compile_time_requirements_plain.ml \
                  compile_time_requirements.ml";
   program = "${test_build_directory}/compile_time_requirements.opt";
   compile_only = "false";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   run;
   check-program-output;
 }
*)

(* A unit that compile-time code requires is a requirement of the static
   program, which takes it from an archive given to -static-use as a
   link does: the unit that a static binding or a splice aliases, and
   the unit of an external that a splice calls.  The units are
   initialized when the unit is compiled, with a top-level splice or
   without one (compile_time_requirements_plain.ml).  They are not
   requirements of the run-time object, and the program is linked
   without them.  An alias in compile-time code of a unit that is not
   available to compile-time code, which that code uses through the
   unit's compile-time object, requires nothing of the static program.
   The external that the code built by a generator calls is not a
   requirement of the generator's compile-time object, which a static
   program loads without its unit. *)

$let aliased = let module A = Static_alias in 1
$let through_object =
  let module O = Compile_time_requirements_object in O.static
let compared =
  $(let module A = Splice_alias in
    Expr.int (aliased + through_object
              + Splice_external.compare_strings "a" "a"))
let generated = $(Quoting.compare ())
let () = Printf.printf "%d %d\n" compared generated
