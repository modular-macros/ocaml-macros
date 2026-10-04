(* TEST
 expect;
*)

(* A match that is exhaustive only by an equation uses the equation, as
   a conversion does: quoted code that holds such a match carries the
   evidence of the equation, and is refused outside the match case
   where the equation holds. *)

type (_, _) eql = Refl : ('a, 'a) eql
type _ t = A : int ref -> 'x t | B : int -> string t
;;
[%%expect{|
type (_, _) eql = Refl : ('a, 'a) eql
type _ t = A : int ref -> 'x t | B : int -> string t
|}]

(* Where [a = int], a value of type [a t] is built by [A] alone. *)
$let[..] stash : type a. (a, int) eql expr -> (a t -> int) expr = fun r ->
  let cell : (a t -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl ->
           $(cell := Some << fun (v : a t) -> match v with A n -> !n >>;
             << () >>) >> in
  Option.get !cell
;;
[%%expect{|
$val[..] stash : ('a, int) eql expr -> ('a t -> int) expr = <fun>
|}]

let f : string t -> int =
  $(stash (<< assert false >> : (string, int) eql expr))
;;
[%%expect{|
Line 2, characters 4-55:
2 |   $(stash (<< assert false >> : (string, int) eql expr))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]

(* The same with the constructor in a binding and in a parameter. *)
$let[..] bound : type a. (a, int) eql expr -> (a t -> int) expr = fun r ->
  let cell : (a t -> int) expr option ref = ref None in
  let _ : unit expr =
    << match $r with
       | Refl ->
           $(cell := Some << fun (v : a t) -> let A n = v in !n >>;
             << () >>) >> in
  Option.get !cell
let g : string t -> int =
  $(bound (<< assert false >> : (string, int) eql expr))
;;
[%%expect{|
$val[..] bound : ('a, int) eql expr -> ('a t -> int) expr = <fun>
Line 10, characters 4-55:
10 |   $(bound (<< assert false >> : (string, int) eql expr))
         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]
