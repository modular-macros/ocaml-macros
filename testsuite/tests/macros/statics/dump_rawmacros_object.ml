(* TEST
 flags = "-c -drawmacros-object -dno-unique-ids -dno-locations";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* -drawmacros-object prints the code of the compile-time object of the
   unit before it is simplified: the static binding [m] of the module,
   bound to the variable [k], is a binding still, where the
   simplification puts [k] in its place. *)

$let k = 20 + 1
let x = 1
module M = struct $let m = k end
$let twice = k + k
