(* TEST
 readonly_files = "splice_evidence.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh splice_evidence.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh splice_evidence.sh native";
   script;
   check-program-output;
 }
*)

(* A static program that fails without a report of its own leaves its
   evidence beside the output, at the names that the report gives: the
   static program, the compile-time object of its unit, its object list
   and the archive cut down for it.  The
   static program holds no name of a file, so it is the same at every
   compilation of the unit, and so is what -dstatic prints, and the files
   kept can be run again from another directory.  A later run that ends
   otherwise, by a success or by a located failure, removes them, and
   leaves nothing of its own.  The script splice_evidence.sh compiles the
   units; this file is not compiled. *)
