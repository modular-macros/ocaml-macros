(* TEST
 readonly_files = "lr_missing.mli lr_needs_missing.ml lr_raises.ml";
 readonly_files += " lr_needs_raises.ml lr_corrupt.mli lr_needs_corrupt.ml";
 readonly_files += " load_corrupt.truncated";
 setup-ocamlc.byte-build-env;
 all_modules = "lr_missing.mli lr_needs_missing.ml lr_raises.ml";
 all_modules += " lr_needs_raises.ml lr_corrupt.mli lr_needs_corrupt.ml";
 compile_only = "true";
 ocamlc.byte;
 script = "cp load_corrupt.truncated lr_corrupt.cmo";
 script;
 flags = "-I .";
 ocaml;
 check-ocaml-output;
*)

(* #load_rec loads the units that a unit requires first.  A required unit
   whose object cannot be found is left for the load of the unit to
   report; one whose object cannot be loaded, being truncated or failing
   in its initialization, stops the load.  The session goes on. *)

#load_rec "lr_needs_missing.cmo";;
#load_rec "lr_needs_corrupt.cmo";;
#load_rec "lr_needs_raises.cmo";;
let a = 1;;
