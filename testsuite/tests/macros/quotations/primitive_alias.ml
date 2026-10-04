(* TEST
 expect;
*)

(* An alias of a primitive is the primitive under another name: like a
   declared primitive, it is usable in code of every level. *)

external len = String.length
external next : int -> int = succ
[%%expect {|
external len : string -> int = "%string_length"
external next : int -> int = "%succint"
|}]

(* In a static binding and in a top-level splice. *)
$let n = len "four"
let m = $(Expr.int (next n + len "ab"))
[%%expect {|
$val n : int = 4
val m : int = 7
|}]

(* In the code that a generator builds. *)
$let[..] g x = << len $x + next $(Expr.int n) >>
let k = $(g << "abc" >>)
[%%expect {|
$val[..] g : string expr -> int expr = <fun>
val k : int = 8
|}]

(* In a quotation and in a splice within it. *)
let c = << fun s -> len s + $(Expr.int (len "xyz")) >>
[%%expect {|
val c : (string -> int) expr = <code (function s (+ (string.length s) 3))>
|}]

(* A static binding and a generator are not primitives. *)
external f = n
[%%expect {|
Line 1, characters 13-14:
1 | external f = n
                 ^
Error: This identifier should be a primitive, but it is bound to
       a regular value.
|}]

external h = g
[%%expect {|
Line 1, characters 13-14:
1 | external h = g
                 ^
Error: This identifier should be a primitive, but it is bound to
       a regular value.
|}]
