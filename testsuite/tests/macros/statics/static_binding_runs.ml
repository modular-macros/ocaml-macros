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

(* A static binding runs when its unit is compiled, whether or not the
   unit has a splice or applies a template. *)

$let () = print_endline "the static binding runs"
