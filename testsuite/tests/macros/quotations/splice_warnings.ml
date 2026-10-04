(* TEST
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

(* The code of a top-level splice is translated more than once: to find
   the variables it captures, and to run it.  A warning of its
   translation is reported once. *)

let x = $(let f = fun y -> y + 1 [@@inline] [@@inline] in ignore (f 1); << 1 >>)
