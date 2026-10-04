(* TEST
 toplevel;
*)

(* A static binding that raises is reported as the failure of the
   compile-time part of its phrase, which leaves nothing behind. *)

$let x = "before";;
$let x : int = failwith "at compile time";;
let a = $(Expr.string x);;
$let y = 1  $let z : int = raise Exit;;
let b = $(Expr.int y);;
