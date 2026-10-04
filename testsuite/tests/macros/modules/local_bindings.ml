(* TEST
 expect;
*)

(* A module bound in an expression may not have compile-time
   components, even hidden by a signature; a module type bound in an
   expression is checked likewise, a recursive module bound in an
   expression may not contain compile-time code, as any recursive
   module, and a compile-time constructor may not be declared in an
   expression. *)

type t = ..
;;
[%%expect{|
type t = ..
|}]

let a = let module M = (struct type t += $A end : sig end) in 0
;;
[%%expect{|
Line 1, characters 12-58:
1 | let a = let module M = (struct type t += $A end : sig end) in 0
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: A locally bound module cannot have compile-time components
       (generators, templates, static bindings,
       or compile-time constructors).
       Bind it at the top level of a structure instead.
|}]

let a = let module M = (struct exception $E end : sig end) in 0
;;
[%%expect{|
Line 1, characters 12-58:
1 | let a = let module M = (struct exception $E end : sig end) in 0
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: A locally bound module cannot have compile-time components
       (generators, templates, static bindings,
       or compile-time constructors).
       Bind it at the top level of a structure instead.
|}]

let a = let module rec A : sig val x : int end = struct let x = 1 end in A.x
;;
[%%expect{|
val a : int = 1
|}]

let a =
  let module rec A : sig $val x : int end = struct $let x = 1 end in 0
;;
[%%expect{|
Line 2, characters 51-61:
2 |   let module rec A : sig $val x : int end = struct $let x = 1 end in 0
                                                       ^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

let a = let module rec A : sig end = struct $let x = 1 end in 0
;;
[%%expect{|
Line 1, characters 44-54:
1 | let a = let module rec A : sig end = struct $let x = 1 end in 0
                                                ^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

let a = let module type S = sig val x : int end in 0
;;
[%%expect{|
val a : int = 0
|}]

let a = let type t += $A in 1
;;
[%%expect{|
Line 1, characters 12-24:
1 | let a = let type t += $A in 1
                ^^^^^^^^^^^^
Error: A compile-time constructor cannot be declared in an expression.
       Declare it at the top level of a structure instead.
|}]
