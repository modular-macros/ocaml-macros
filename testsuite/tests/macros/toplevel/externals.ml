(* TEST
 toplevel;
*)

(* A phrase may declare a primitive beside its static bindings: the
   primitive is a run-time binding, usable by later phrases. *)

external id : int -> int = "%identity" $let s = 3;;
let a = id $(Expr.int s);;
$let t = 4  external succ' : int -> int = "%succint"  let b = succ' 1;;
let c = succ' $(Expr.int t);;

(* Compile-time code may bind and pack a module of an earlier phrase
   that has no run-time contents. *)

module N = struct type t = int let x = 1 module I = struct end end;;
$let m = let module Q = (N : sig type t = int end) in (2 : Q.t);;
$let m2 = let module Q = (N.I : sig end) in 1;;
module type E = sig end;;
$let p = (module N : E);;
let d = $(Expr.int (m + m2));;
