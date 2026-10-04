(* TEST
 flags = "-c -dmacros-object -dno-unique-ids -dno-locations";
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

(* -dmacros-object prints the code of the compile-time object of the
   unit: its static bindings, and a placeholder for each run-time
   component. *)

$let k = 20 + 1
let x = 1
$let twice = k + k
