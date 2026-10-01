(* TEST
 readonly_files = "macros_object_stale.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh macros_object_stale.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh macros_object_stale.sh native";
   script;
   check-program-output;
 }
*)

(* Under -macros-object none a compilation writes no compile-time object
   and leaves one that an earlier compilation wrote, which the build
   system is to have written for this version of the unit.  When it has
   not, a client reads the earlier version's compile-time values
   (a limitation, which this test pins).  The script
   macros_object_stale.sh compiles the units; this file is not
   compiled. *)
