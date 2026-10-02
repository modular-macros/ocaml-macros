(* TEST
 readonly_files = "static_use_newline.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh static_use_newline.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh static_use_newline.sh native";
   script;
   check-program-output;
 }
*)

(* The list of the objects that the runner loads holds any file name: an
   object given to -static-use in a directory whose name has a newline
   is loaded, and so is the static program of a unit compiled there.
   Nothing of the run of the static program is left beside the output,
   and the object does not depend on where the run was.  The script
   static_use_newline.sh compiles this file in such a directory. *)

let () = Printf.printf "%d\n" $(Expr.int Static_use_newline_helper.n)
