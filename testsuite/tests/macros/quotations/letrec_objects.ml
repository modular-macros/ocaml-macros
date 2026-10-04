(* TEST
 expect;
*)

(* Objects in recursive definitions: at run time, an object that uses
   the variable being defined, in an inherited class or an initializer,
   is refused, and one that does not is accepted; in a quotation, an
   object is refused. *)

class c = object end
;;
[%%expect{|
class c : object  end
|}]

let rec o = object inherit c method m = o end
;;
[%%expect{|
Line 1, characters 12-45:
1 | let rec o = object inherit c method m = o end
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec o = object initializer ignore o end
;;
[%%expect{|
Line 1, characters 12-43:
1 | let rec o = object initializer ignore o end
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

let rec o = object inherit let y = 1 in object method y = y end end
let n = o#y
;;
[%%expect{|
val o : < y : int > = <obj>
val n : int = 1
|}]

let q =
  << let rec o = object inherit let y = 1 in object method y = y end end in
     o >>
;;
[%%expect{|
Line 2, characters 17-72:
2 |   << let rec o = object inherit let y = 1 in object method y = y end end in
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Objects and classes are not yet supported in quotations,
       or in compile-time code.
|}]
