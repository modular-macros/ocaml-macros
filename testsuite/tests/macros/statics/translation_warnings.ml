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

(* The compile-time part of a unit is translated more than once: for
   the compile-time object, for the static program, and to find the
   variables that the generators capture.  A warning of its translation
   is reported once. *)

$let v = let f = fun y -> y + 1 [@@inline] [@@inline] in f 1
$let[..] g () = let h = fun y -> y + 2 [@@inline] [@@inline] in Expr.int (h v)
let x = $(g ())
