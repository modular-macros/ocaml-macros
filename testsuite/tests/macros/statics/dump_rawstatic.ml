(* TEST
 readonly_files = "dump_rawstatic.sh";
 setup-ocamlc.byte-build-env;
 script = "sh dump_rawstatic.sh";
 script;
 check-program-output;
*)

(* -drawstatic prints the static program of the unit before it is
   simplified, and -dstatic after: the function of a splice is bound
   where the splice is in the first, and the simplification puts it
   where it is called. *)

$let k = 20 + 1
let y = $(Expr.int k)
