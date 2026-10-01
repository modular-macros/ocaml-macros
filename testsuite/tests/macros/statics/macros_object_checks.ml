(* TEST
 readonly_files = "macros_object_checks.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh macros_object_checks.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh macros_object_checks.sh native";
   script;
   check-program-output;
 }
*)

(* Whether a unit is accepted, and what it is told, does not depend on
   -macros-object, which says only whether the compile-time object is
   written.  The compile-time part of a unit that has one is checked
   under each mode, with or without a splice of its own, under an open
   too, and its diagnostics, errors and warnings, are reported once:
   a static binding that captures a run-time name of its unit, an
   object in a static binding or in a generator, and the warnings of
   the translation and of the simplification of compile-time code.
   When a splice and a later static binding both have an error, the
   error reported is the same under every mode.  A
   valid unit compiled under none writes no compile-time object, and
   its object is the same under every mode.  The script
   macros_object_checks.sh compiles the units; this file is not
   compiled. *)
