(* TEST
 expect;
*)

(* A splice in a recursive definition of values dereferences every value
   of the group that its quotations mention, whatever its body does with
   them: a splice in a guarded position that quotes another value of the
   group is refused, even where the code that it builds would only store
   the value. *)

type t = { v : int; next : t }
[%%expect{|
type t = { v : int; next : t; }
|}]

let rec c = { v = 3; next = $(<< d >>) }
and d = { v = 4; next = c }
[%%expect{|
Line 1, characters 12-40:
1 | let rec c = { v = 3; next = $(<< d >>) }
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec a = 1 :: $(<< b >>)
and b = 2 :: a
[%%expect{|
Line 1, characters 12-27:
1 | let rec a = 1 :: $(<< b >>)
                ^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec x = { v = 1; next = $(let c = << x >> in c) }
[%%expect{|
Line 1, characters 12-53:
1 | let rec x = { v = 1; next = $(let c = << x >> in c) }
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* The code that a splice builds may dereference a value that a
   quotation mentions under a function of the splice's body. *)

$let ( let* ) () (f : unit -> int expr) = f ()
let rec x = { v = $(let* () = () in << x.next.v >>); next = x }
[%%expect{|
$val ( let* ) : unit -> (unit -> int expr) -> int expr = <fun>
Line 2, characters 12-63:
2 | let rec x = { v = $(let* () = () in << x.next.v >>); next = x }
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* A function in the quotation does not delay the use. *)

type u = { w : int; later : unit -> u }
let rec c = { w = 3; later = $(<< fun () -> d >>) }
and d = { w = 4; later = fun () -> c }
[%%expect{|
type u = { w : int; later : unit -> u; }
Line 2, characters 12-51:
2 | let rec c = { w = 3; later = $(<< fun () -> d >>) }
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* The same holds in a recursive definition inside a quotation. *)

let n = $(<< let rec a = 1 :: $(<< b >>) and b = 2 :: a in List.hd a >>)
[%%expect{|
Line 1, characters 25-40:
1 | let n = $(<< let rec a = 1 :: $(<< b >>) and b = 2 :: a in List.hd a >>)
                             ^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* A splice that quotes nothing of the group is accepted in a guarded
   position, and a quotation built at the level of the definitions keeps
   its rule. *)

let rec x = { v = $(<< 1 >>); next = x }
let rec q : int expr list = << 1 >> :: q
[%%expect{|
val x : t = {v = 1; next = <cycle>}
val q : int expr list = [<code 1>; <cycle>]
|}]
