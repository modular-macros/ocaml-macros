(* TEST
 expect;
*)

(* Quoted code whose match is exhaustive only by an equation of the match
   case where it is built, or whose refutation case is refuted only by
   such an equation, uses the equation: it is refused outside the case.
   The forms: a [function], a match on a tuple, two missing constructors,
   a constructor made impossible by its argument, a refutation case, a
   refutation case beside a polymorphic variant, and a polymorphic variant
   given by the equation. *)

type (_, _) eql = Refl : ('a, 'a) eql
type _ t = A : int ref -> 'x t | B : int -> string t
type _ u = C : int ref -> 'x u | D : int -> string u | E : int -> string u
type _ e = Int : int e
type _ v = F : int ref -> 'x v | G : 'x e * int -> 'x v
type _ w = H : int ref -> 'x w | K : int -> [ `Q ] w
;;
[%%expect{|
type (_, _) eql = Refl : ('a, 'a) eql
type _ t = A : int ref -> 'x t | B : int -> string t
type _ u = C : int ref -> 'x u | D : int -> string u | E : int -> string u
type _ e = Int : int e
type _ v = F : int ref -> 'x v | G : 'x e * int -> 'x v
type _ w = H : int ref -> 'x w | K : int -> [ `Q ] w
|}]

$let[..] by_function : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  let cell : (a t -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl -> $(cell := Some << function A n -> !n >>; << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] by_function : ('a, int) eql expr -> ('a t -> int) expr = <fun>
|}]

let f : string t -> int =
  $(by_function (<< assert false >> : (string, int) eql expr))
;;
[%%expect{|
Line 2, characters 4-61:
2 |   $(by_function (<< assert false >> : (string, int) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] by_tuple : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  let cell : (a t -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl ->
           $(cell := Some << fun v -> match (v, 0) with (A n, _) -> !n >>;
             << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] by_tuple : ('a, int) eql expr -> ('a t -> int) expr = <fun>
|}]

let f : string t -> int =
  $(by_tuple (<< assert false >> : (string, int) eql expr))
;;
[%%expect{|
Line 2, characters 4-58:
2 |   $(by_tuple (<< assert false >> : (string, int) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] two_missing : type a. (a, int) eql expr -> (a u -> int) expr =
  fun r ->
  let cell : (a u -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl -> $(cell := Some << fun v -> match v with C n -> !n >>;
                   << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] two_missing : ('a, int) eql expr -> ('a u -> int) expr = <fun>
|}]

let f : string u -> int =
  $(two_missing (<< assert false >> : (string, int) eql expr))
;;
[%%expect{|
Line 2, characters 4-61:
2 |   $(two_missing (<< assert false >> : (string, int) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] by_argument : type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  let cell : (a v -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl -> $(cell := Some << fun v -> match v with F n -> !n >>;
                   << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] by_argument : ('a, string) eql expr -> ('a v -> int) expr = <fun>
|}]

let f : int v -> int =
  $(by_argument (<< assert false >> : (int, string) eql expr))
;;
[%%expect{|
Line 2, characters 4-61:
2 |   $(by_argument (<< assert false >> : (int, string) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] refuted : type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  let cell : (a v -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl ->
           $(cell := Some << fun v -> match v with F n -> !n | G (_, _) -> . >>;
             << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] refuted : ('a, string) eql expr -> ('a v -> int) expr = <fun>
|}]

let f : int v -> int =
  $(refuted (<< assert false >> : (int, string) eql expr))
;;
[%%expect{|
Line 2, characters 4-57:
2 |   $(refuted (<< assert false >> : (int, string) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] refuted_beside_variant :
    type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  let cell : (a v -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl ->
           $(cell := Some << fun v -> match (v, `X) with
                                     | (F n, `X) -> !n
                                     | (G (_, _), _) -> . >>;
             << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] refuted_beside_variant : ('a, string) eql expr -> ('a v -> int) expr =
  <fun>
|}]

let f : int v -> int =
  $(refuted_beside_variant (<< assert false >> : (int, string) eql expr))
;;
[%%expect{|
Line 2, characters 4-72:
2 |   $(refuted_beside_variant (<< assert false >> : (int, string) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

$let[..] by_variant :
    type a. (a, [ `P of int ref ]) eql expr -> (a w -> int) expr =
  fun r ->
  let cell : (a w -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl -> $(cell := Some << fun v -> match v with H n -> !n >>;
                   << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] by_variant : ('a, [ `P of int ref ]) eql expr -> ('a w -> int) expr =
  <fun>
|}]

let f : [ `Q ] w -> int =
  $(by_variant (<< assert false >> : ([ `Q ], [ `P of int ref ]) eql expr))
;;
[%%expect{|
Line 2, characters 4-74:
2 |   $(by_variant (<< assert false >> : ([ `Q ], [ `P of int ref ]) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]
