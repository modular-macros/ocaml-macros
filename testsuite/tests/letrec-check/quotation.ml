(* TEST
 expect;
*)

(* A quotation builds a value, as a constructor does, and its splices run
   when it is evaluated, whatever the quoted code around them: a
   recursive definition whose quotation splices the variable being
   defined reads it before it is defined. *)

let rec x : (unit -> int) expr = << fun () -> 1 + ($x) () >>
[%%expect{|
Line 1, characters 33-60:
1 | let rec x : (unit -> int) expr = << fun () -> 1 + ($x) () >>
                                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let v = $(let rec c : int expr = << 1 + $c >> in c)
[%%expect{|
Line 1, characters 33-45:
1 | let v = $(let rec c : int expr = << 1 + $c >> in c)
                                     ^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec f : unit -> int expr = fun () -> << 1 + $(f ()) >>
[%%expect{|
val f : unit -> int expr = <fun>
|}]

let rec l : int expr list = << 1 >> :: l
[%%expect{|
val l : int expr list = [<code 1>; <cycle>]
|}]

(* A splice outside a quotation dereferences every variable that its
   quotations mention, whatever its body does with them. *)

let rec m : int list = 1 :: $(<< m >>)
[%%expect{|
Line 1, characters 23-38:
1 | let rec m : int list = 1 :: $(<< m >>)
                           ^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec n : int list = 1 :: $(<< List.tl n >>)
[%%expect{|
Line 1, characters 23-46:
1 | let rec n : int list = 1 :: $(<< List.tl n >>)
                           ^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
