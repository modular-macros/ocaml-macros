(* TEST
 expect;
*)

(* Packages and local modules in compile-time code.  A functor
   application cannot be packed there when the package type has values
   or constructors.  A module of the unit is packed member by member: a
   generator is not a value, and a run-time constructor is not one of
   compile-time code.  A structure built there may be packed with a
   constructor, a submodule, or a submodule of abstract module type.  A
   local module may have an alias submodule, and one that includes a
   run-time module has its values at run time. *)

module type S = sig val x : int end
module type E = sig exception E end
module F (X : sig end) = struct let x = 1 exception E end
;;
[%%expect{|
module type S = sig val x : int end
module type E = sig exception E end
module F : (X : sig end) -> sig val x : int exception E end
|}]

$let[..] g () = ignore (module F (struct end) : S); << 0 >>
;;
[%%expect{|
Line 1, characters 31-45:
1 | $let[..] g () = ignore (module F (struct end) : S); << 0 >>
                                   ^^^^^^^^^^^^^^
Error: This module cannot be packed here, in compile-time code
       (the body of a generator or of a splice):
       the module is made at run time,
       so its contents are not available to build the package.
       Pack a module from a compile-time library
       (a directory given to "-I-static"),
       or build the package inside a quotation.
|}]

$let[..] g () = ignore (module F (struct end) : E); << 0 >>
;;
[%%expect{|
Line 1, characters 31-45:
1 | $let[..] g () = ignore (module F (struct end) : E); << 0 >>
                                   ^^^^^^^^^^^^^^
Error: This module cannot be packed here, in compile-time code
       (the body of a generator or of a splice):
       the module is made at run time,
       so its contents are not available to build the package.
       Pack a module from a compile-time library
       (a directory given to "-I-static"),
       or build the package inside a quotation.
|}]

module type G = sig val g : int expr -> int expr end
module M = struct $let[..] g x = << $x + 1 >> end
$let p = (module M : G)
;;
[%%expect{|
module type G = sig val g : int expr -> int expr end
module M : sig $val[..] g : int expr -> int expr end
Line 3, characters 17-18:
3 | $let p = (module M : G)
                     ^
Error: Signature mismatch:
       Modules do not match:
         sig $val[..] g : int expr -> int expr end
       is not included in
         G
       Values do not match:
         $val[..] g : int expr -> int expr
       is not included in
         val g : int expr -> int expr
       One is a generator ($val[..]) and the other is not
|}]

module R = struct exception E end
$let p = (module R : E)
;;
[%%expect{|
module R : sig exception E end
Line 2, characters 17-18:
2 | $let p = (module R : E)
                     ^
Error: Signature mismatch:
       Modules do not match: sig exception E end is not included in E
       Extension declarations do not match:
         type exn += E
       is not included in
         type exn += E
       The first is made at run time, but this package is built in
       compile-time code,
       which holds only compile-time constructors.
|}]

$let p = (module struct exception E end : E)
$let n = let module W = (val p) in try raise W.E with W.E -> 7
let n = $(Expr.int n)
;;
[%%expect{|
$val p : (module E) = <module>
$val n : int = 7
val n : int = 7
|}]

module type N = sig module N : sig type t val x : int end end
$let w = (module struct module N = struct type t = int let x = 3 end end : N)
$let n = let module W = (val w) in W.N.x
let n = $(Expr.int n)
;;
[%%expect{|
module type N = sig module N : sig type t val x : int end end
$val w : (module N) = <module>
$val n : int = 3
val n : int = 3
|}]

module type A = sig module type T module M : T end
$let w = (module struct module type T = sig end module M = struct end end : A)
;;
[%%expect{|
module type A = sig module type T module M : T end
$val w : (module A) = <module>
|}]

$let v = let module M = struct module L = Stdlib.List let x = 1 end in M.x
let v = $(Expr.int v)
;;
[%%expect{|
$val v : int = 1
val v : int = 1
|}]

module A = struct module B = struct let x = 1 end end
$let v = let module C = struct include A end in C.B.x
;;
[%%expect{|
module A : sig module B : sig val x : int end end
Line 2, characters 48-53:
2 | $let v = let module C = struct include A end in C.B.x
                                                    ^^^^^
Error: "C.B.x" is bound at run time, but this use is in compile-time code.
|}]
