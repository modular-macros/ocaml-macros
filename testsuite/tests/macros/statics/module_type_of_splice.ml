(* TEST
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A splice in the operand of module type of is typed and not run.
   The static bindings of the unit run when it is compiled, as they do
   in a unit without a splice: the compilation prints the line. *)

$let () = print_endline "initializer"
module type T = module type of struct let x = $(<< 1 >>) end
