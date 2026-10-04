(* TEST
 readonly_files = "macros_object_failure.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh macros_object_failure.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh macros_object_failure.sh native";
   script;
   check-program-output;
 }
*)

(* The compile-time object of a unit appears at its name only when the
   compilation of the unit has succeeded.  A compilation that fails in
   its static program, in its back end, or on a warning that is an error
   leaves no object, nor anything under another name, and a client of
   the unit's compile-time part is rejected.  The object is written
   under another name while the compilation runs, so that its own static
   program does not see it at its name.  A failed compilation leaves the
   name as it found it: an object of an earlier compilation stays,
   whether of another version of the unit or of the same unit by
   another compiler.  The script macros_object_failure.sh compiles the
   units; this file is not compiled. *)
