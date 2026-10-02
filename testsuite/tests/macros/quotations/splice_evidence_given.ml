(* TEST
 readonly_files = "splice_evidence_given.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh splice_evidence_given.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh splice_evidence_given.sh native";
   script;
   check-program-output;
 }
*)

(* A static program that fails without a report of its own leaves its
   evidence beside the output, the archives cut down for it numbered in
   turn; its object list names the objects given whole where they are,
   and can be run again by hand.  The runner, run by hand, reports an
   object list that it cannot read, and a call with other arguments.
   The script splice_evidence_given.sh compiles the units; this file is
   not compiled. *)
