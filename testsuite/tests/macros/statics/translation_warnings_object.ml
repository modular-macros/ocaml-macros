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

(* A unit with no top-level splice has no static program: the
   translation for the compile-time object reports the warnings of the
   compile-time part. *)

$let v = let f = fun y -> y + 1 [@@inline] [@@inline] in f 1
$let[..] g () = let h = fun y -> y + 2 [@@inline] [@@inline] in Expr.int (h v)
