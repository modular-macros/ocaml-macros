(* TEST
 readonly_files = "required_units_alias.ml required_units_external.ml \
                   required_units_plain.ml required_units_quoted.ml \
                   required_units_template.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "required_units_alias.ml required_units_external.ml";
   compile_only = "true";
   ocamlc.byte;
   program = "required_units.cma";
   flags = "-a";
   all_modules = "required_units_alias.cmo required_units_external.cmo";
   compile_only = "false";
   ocamlc.byte;
   flags = "";
   {
     program = "${test_build_directory}/plain.byte";
     all_modules = "required_units.cma required_units_plain.ml";
     ocamlc.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/staged.byte";
     all_modules = "required_units.cma required_units.ml";
     ocamlc.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/quoted.byte";
     all_modules = "required_units.cma required_units_quoted.ml";
     ocamlc.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/template.byte";
     all_modules = "required_units.cma required_units_template.ml";
     ocamlc.byte;
     run;
     check-program-output;
   }{
     flags = "-no-alias-deps";
     reference =
       "${test_source_directory}/required_units.no_alias_deps.reference";
     {
       program = "${test_build_directory}/plain_no_alias_deps.byte";
       all_modules = "required_units.cma required_units_plain.ml";
       ocamlc.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/staged_no_alias_deps.byte";
       all_modules = "required_units.cma required_units.ml";
       ocamlc.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/quoted_no_alias_deps.byte";
       all_modules = "required_units.cma required_units_quoted.ml";
       ocamlc.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/template_no_alias_deps.byte";
       all_modules = "required_units.cma required_units_template.ml";
       ocamlc.byte;
       run;
       check-program-output;
     }
   }
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "required_units_alias.ml required_units_external.ml";
   compile_only = "true";
   ocamlopt.byte;
   program = "required_units.cmxa";
   flags = "-a";
   all_modules = "required_units_alias.cmx required_units_external.cmx";
   compile_only = "false";
   ocamlopt.byte;
   flags = "";
   {
     program = "${test_build_directory}/plain.opt";
     all_modules = "required_units.cmxa required_units_plain.ml";
     ocamlopt.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/staged.opt";
     all_modules = "required_units.cmxa required_units.ml";
     ocamlopt.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/quoted.opt";
     all_modules = "required_units.cmxa required_units_quoted.ml";
     ocamlopt.byte;
     run;
     check-program-output;
   }{
     program = "${test_build_directory}/template.opt";
     all_modules = "required_units.cmxa required_units_template.ml";
     ocamlopt.byte;
     run;
     check-program-output;
   }{
     flags = "-no-alias-deps";
     reference =
       "${test_source_directory}/required_units.no_alias_deps.reference";
     {
       program = "${test_build_directory}/plain_no_alias_deps.opt";
       all_modules = "required_units.cmxa required_units_plain.ml";
       ocamlopt.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/staged_no_alias_deps.opt";
       all_modules = "required_units.cmxa required_units.ml";
       ocamlopt.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/quoted_no_alias_deps.opt";
       all_modules = "required_units.cmxa required_units_quoted.ml";
       ocamlopt.byte;
       run;
       check-program-output;
     }{
       program = "${test_build_directory}/template_no_alias_deps.opt";
       all_modules = "required_units.cmxa required_units_template.ml";
       ocamlopt.byte;
       run;
       check-program-output;
     }
   }
 }
*)

(* A unit with a top-level splice requires at run time the units that
   it would require without the splice, and a program takes them from an
   archive as it does for such a unit.  Here the unit requires the unit
   that a module alias names, under the alias dependencies of the default
   and not under -no-alias-deps, and the unit of an external that it
   calls, in both.  The code that a splice of the unit builds requires
   the same units as code written in the unit (required_units_quoted.ml),
   and so does the body of a template that the unit applies
   (required_units_template.ml), which also compiles the unit through a
   static program.  The unit without its splice is
   required_units_plain.ml, and every program prints what that one
   prints under the same options. *)

module Alias = Required_units_alias
let () =
  Printf.printf "compare = %d\n"
    (Required_units_external.compare_strings "a" "a")
let _ = $(<< () >>)
