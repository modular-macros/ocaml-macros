(* TEST
 expect;
*)

(* The right-hand side of a recursive module binding may not contain
   compile-time code, at the top level of the module's structure or
   at any depth inside it: a splice, a static binding, a generator, a
   compile-time constructor, a template, a template application, or a
   module with compile-time components.  The error is located at the
   first such element.  A quotation, a splice inside a quotation and
   the open of a path are accepted, and so is a recursive group inside
   a quotation or inside compile-time code. *)

module T $(X : sig val n : int end) = struct let v = X.n + 1 end
module V = struct let n = 41 end
module C = struct $let s = 41 end
module MF (X : sig val n : int end) = struct
  $let s = 1
  let v = X.n + $(Expr.int s)
end
type ext = ..
;;
[%%expect{|
module T : $(X : sig val n : int end) -> sig val v : int end
module V : sig val n : int end
module C : sig $val s : int end
module MF : (X : sig val n : int end) -> sig $val s : int val v : int end
type ext = ..
|}]

(* At the top level of a member *)

module rec A : sig val v : int end = struct let v = $(<< 42 >>) end
;;
[%%expect{|
Line 1, characters 52-63:
1 | module rec A : sig val v : int end = struct let v = $(<< 42 >>) end
                                                        ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val f : unit -> int end = struct
  let f () = $(<< B.n >>) + 1
end
and B : sig val n : int end = struct let n = 41 end
;;
[%%expect{|
Line 2, characters 13-25:
2 |   let f () = $(<< B.n >>) + 1
                 ^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  $let s = 41
  let v = 42
end
;;
[%%expect{|
Line 2, characters 2-13:
2 |   $let s = 41
      ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig $val[..] g : unit -> int expr end = struct
  $let[..] g () = << 42 >>
end
;;
[%%expect{|
Line 2, characters 2-26:
2 |   $let[..] g () = << 42 >>
      ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct exception $E of int end
;;
[%%expect{|
Line 1, characters 32-51:
1 | module rec A : sig end = struct exception $E of int end
                                    ^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct type ext += $K end
;;
[%%expect{|
Line 1, characters 32-46:
1 | module rec A : sig end = struct type ext += $K end
                                    ^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct
  module U $(X : sig val n : int end) = struct let v = X.n end
end
;;
[%%expect{|
Line 2, characters 11-62:
2 |   module U $(X : sig val n : int end) = struct let v = X.n end
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  module R = T$(V)
  let v = R.v
end
;;
[%%expect{|
Line 2, characters 13-18:
2 |   module R = T$(V)
                 ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = T$(V)
;;
[%%expect{|
Line 1, characters 37-42:
1 | module rec A : sig val v : int end = T$(V)
                                         ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  module M = MF (V)
  let v = M.v
end
;;
[%%expect{|
Line 2, characters 13-19:
2 |   module M = MF (V)
                 ^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct include C end
;;
[%%expect{|
Line 1, characters 40-41:
1 | module rec A : sig end = struct include C end
                                            ^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

(* Nested inside a member *)

module rec A : sig val v : int end = struct
  module N = struct let x = $(<< 42 >>) end
  let v = N.x
end
;;
[%%expect{|
Line 2, characters 28-39:
2 |   module N = struct let x = $(<< 42 >>) end
                                ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct
  module N = struct module M = struct $let s = 1 end end
end
;;
[%%expect{|
Line 2, characters 38-48:
2 |   module N = struct module M = struct $let s = 1 end end
                                          ^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig
  module F : functor (X : sig end) -> sig val v : int end
end = struct
  module F (X : sig end) = struct
    $let[..] g () = << 42 >>
    let v = $(g ())
  end
end
;;
[%%expect{|
Line 5, characters 4-28:
5 |     $let[..] g () = << 42 >>
        ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct
  module F (X : sig end) = struct exception $E end
end
;;
[%%expect{|
Line 2, characters 34-46:
2 |   module F (X : sig end) = struct exception $E end
                                      ^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig end = struct
  module N = struct module R = T$(V) end
end
;;
[%%expect{|
Line 2, characters 31-36:
2 |   module N = struct module R = T$(V) end
                                   ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  module rec N : sig val x : int end = struct let x = $(<< 42 >>) end
  let v = N.x
end
;;
[%%expect{|
Line 2, characters 54-65:
2 |   module rec N : sig val x : int end = struct let x = $(<< 42 >>) end
                                                          ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  let v = let module L = struct let x = $(<< 42 >>) end in L.x
end
;;
[%%expect{|
Line 2, characters 40-51:
2 |   let v = let module L = struct let x = $(<< 42 >>) end in L.x
                                            ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  let v = (object method m = $(<< 42 >>) end)#m
end
;;
[%%expect{|
Line 2, characters 29-40:
2 |   let v = (object method m = $(<< 42 >>) end)#m
                                 ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

(* In the body of a functor and of a template *)

module F (X : sig end) = struct
  module rec A : sig val v : int end = struct let v = $(<< 42 >>) end
end
;;
[%%expect{|
Line 2, characters 54-65:
2 |   module rec A : sig val v : int end = struct let v = $(<< 42 >>) end
                                                          ^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module U $(X : sig end) = struct
  module rec A : sig val v : int end = struct
    module R = T$(V)
    let v = R.v
  end
end
;;
[%%expect{|
Line 3, characters 15-20:
3 |     module R = T$(V)
                   ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = struct
  $let (a, _z) = (41, 0)
  let v = $(Expr.int a) + 1
end
;;
[%%expect{|
Line 2, characters 2-24:
2 |   $let (a, _z) = (41, 0)
      ^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig module F : $(X : sig val n : int end) -> sig end end =
struct
  module F $(X : sig val n : int end) = struct module I = A.F$(X) end
end
;;
[%%expect{|
Line 3, characters 11-69:
3 |   module F $(X : sig val n : int end) = struct module I = A.F$(X) end
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec F : functor (X : sig val n : int end) -> sig
  $val[..] g : unit -> int expr
end = functor (X : sig val n : int end) -> struct
  $let[..] g () = << X.n >>
end
;;
[%%expect{|
Line 4, characters 2-27:
4 |   $let[..] g () = << X.n >>
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

(* A template application as a binding, under a constraint, as the
   argument of a functor, as a later binding, and in functor bodies *)

module Id (X : sig val v : int end) = X
;;
[%%expect{|
module Id : (X : sig val v : int end) -> sig val v : int end
|}]

module rec A : sig val v : int end = (T$(V) : sig val v : int end)
;;
[%%expect{|
Line 1, characters 38-43:
1 | module rec A : sig val v : int end = (T$(V) : sig val v : int end)
                                          ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec A : sig val v : int end = Id (T$(V))
;;
[%%expect{|
Line 1, characters 41-46:
1 | module rec A : sig val v : int end = Id (T$(V))
                                             ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module rec B : sig val n : int end = struct let n = 41 end
and A : sig val v : int end = T$(B)
;;
[%%expect{|
Line 2, characters 30-35:
2 | and A : sig val v : int end = T$(B)
                                  ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module G (Y : sig val n : int end) = struct
  module H (Z : sig end) = struct
    module rec A : sig val v : int end = T$(B)
    and B : sig val n : int end = struct let n = Y.n end
  end
end
;;
[%%expect{|
Line 3, characters 41-46:
3 |     module rec A : sig val v : int end = T$(B)
                                             ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module U $(Y : sig end) = struct
  module G (Z : sig end) = struct
    module rec A : sig val v : int end = T$(B)
    and B : sig val n : int end = struct let n = 41 end
  end
end
;;
[%%expect{|
Line 3, characters 41-46:
3 |     module rec A : sig val v : int end = T$(B)
                                             ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

(* In the body of a template: an application, to another module of
   the group or in a cycle through it, and a splice quoting another
   module of the group *)

module U $(Y : sig end) = struct
  module rec A : sig val v : int end = struct
    module R = T$(B)
    let v = R.v
  end
  and B : sig val n : int end = struct let n = A.v end
end
;;
[%%expect{|
Line 3, characters 15-20:
3 |     module R = T$(B)
                   ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module U $(Y : sig end) = struct
  module F (Z : sig end) = struct
    module rec A : sig val v : int end = struct
      module R = T$(B)
      let v = R.v
    end
    and B : sig val n : int end = struct let n = 1 end
  end
end
;;
[%%expect{|
Line 4, characters 17-22:
4 |       module R = T$(B)
                     ^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

module U $(Y : sig end) = struct
  module rec A : sig val v : int end = struct
    let v = $(<< B.n >>) + 1
  end
  and B : sig val n : int end = struct let n = 41 end
end
;;
[%%expect{|
Line 3, characters 12-24:
3 |     let v = $(<< B.n >>) + 1
                ^^^^^^^^^^^^
Error: Compile-time code cannot appear in a recursive module.
       Move it to a module outside the recursive definition.
|}]

(* Accepted *)

module rec A : sig
  val q : int expr
  val r : int expr -> int expr
  val v : int
end = struct
  open C
  let q = << 41 >>
  let r x = << $x + 1 >>
  let v = 42
end
;;
[%%expect{|
module rec A :
  sig val q : int expr val r : int expr -> int expr val v : int end
|}]

module M = struct
  let v =
    $(<< let module rec L : sig val f : int -> int end = struct
           let f n = if n = 0 then 0 else 1 + L.f (n - 1)
         end in L.f 42 >>)
  $let s =
    let module rec L : sig val f : int -> int end = struct
      let f n = if n = 0 then 0 else 1 + L.f (n - 1)
    end in L.f 42
  $let[..] g c =
    << let module rec L : sig val x : int end = struct let x = $c end in
       L.x >>
  let w = $(Expr.int s) + $(g << 42 >>)
end
;;
[%%expect{|
module M :
  sig
    val v : int
    $val s : int
    $val[..] g : int expr -> int expr
    val w : int
  end
|}]
