(* TEST
 expect;
*)

(* An equation of a match in quoted code does not hold in a splice of the
   arm.  A type that the quoted code of the arm uses through the equation
   is not usable through it in the splice. *)

type (_, _) eql = Refl : ('a, 'a) eql
let same_type : 'n -> 'n expr -> unit = fun _ _ -> ()
[%%expect {|
type (_, _) eql = Refl : ('a, 'a) eql
val same_type : 'n -> 'n expr -> unit = <fun>
|}]

(* The type of a variable that the splice binds. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( (fun y ->
           ignore (y : a);
           same_type y << 0 >>;
           res := y;
           << () >>) x ) >> in
  !res
[%%expect {|
Line 7, characters 18-19:
7 |            res := y;
                      ^
Error: The value "y" has type "a" but an expression was expected of type "int"
|}]

(* With the other side of the equation. *)
let cast : type a b. (a, b) eql expr -> b -> a = fun r x ->
  let res : a option ref = ref None in
  let _ = << match $r with Refl ->
     $( (fun y ->
           ignore (y : b);
           same_type y << ((assert false : b) : a) >>;
           res := Some (y : a);
           << () >>) x ) >> in
  Option.get !res
[%%expect {|
Line 7, characters 24-25:
7 |            res := Some (y : a);
                            ^
Error: The value "y" has type "b" but an expression was expected of type "a"
|}]

(* The content of a cell that the splice makes. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( let cell = ref None in
        cell := Some x;
        same_type (Option.get !cell) << 0 >>;
        res := Option.get !cell;
        << () >> ) >> in
  !res
[%%expect {|
Line 7, characters 15-31:
7 |         res := Option.get !cell;
                   ^^^^^^^^^^^^^^^^
Error: This expression has type "a" but an expression was expected of type "int"
|}]

(* A variable of the arm, whose code a splice uses. *)
let conv : type a. (a, int) eql expr -> a expr -> int expr = fun r c ->
  << match $r with Refl ->
       (fun z -> ignore (z : a); ignore (z + 1);
          $(let q = << z >> in ignore (q : int expr); << 0 >>)) $c >>
[%%expect {|
Line 4, characters 39-40:
4 |           $(let q = << z >> in ignore (q : int expr); << 0 >>)) $c >>
                                           ^
Error: The value "q" has type "a expr" but an expression was expected of type
         "int expr"
       Type "a" is not compatible with type "int"
|}]

(* An equation that a parameter introduces. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << (fun (Refl : (a, int) eql) ->
     $( (fun y ->
           ignore (y : a);
           same_type y << 0 >>;
           res := y;
           << () >>) x )) $r >> in
  !res
[%%expect {|
Line 7, characters 18-19:
7 |            res := y;
                      ^
Error: The value "y" has type "a" but an expression was expected of type "int"
|}]

(* A type that the quoted code has used through the equation is still the
   type that the splice knows. *)
let f (type a) (r : (a, int) eql expr) (x : a) : unit expr =
  << match $r with Refl ->
     $( (fun y ->
           ignore (y : a);
           same_type y << 0 >>;
           << () >>) x ) >>
[%%expect {|
val f : ('a, int) eql expr -> 'a -> unit expr = <fun>
|}]

let f (type a) (r : (a, int) eql expr) (x : a) : unit expr =
  let module M = struct type t = a end in
  << match $r with Refl ->
     $( (fun y ->
           ignore (y : M.t);
           same_type y << 0 >>;
           << () >>) x ) >>
[%%expect {|
val f : ('a, int) eql expr -> 'a -> unit expr = <fun>
|}]

(* Code that goes through such a type has used the equation: it is not
   spliced outside the arm. *)
let n : int =
  $(let stash : type a b. (a, b) eql expr -> a expr -> b expr =
      fun r c ->
        let cell : b expr option ref = ref None in
        let _ : unit expr =
          << match $r with
             | Refl ->
                 $( (fun k ->
                       ignore (k : b expr -> unit);
                       k << (assert false : a) >>;
                       cell := None;
                       k << $c >>;
                       << () >>) (fun q -> cell := Some q) ) >> in
        Option.get !cell
    in
    stash (<< assert false >> : (string, int) eql expr) << "hello" >>)
[%%expect {|
Lines 2-16, characters 4-69:
 2 | ....let stash : type a b. (a, b) eql expr -> a expr -> b expr =
 3 |       fun r c ->
 4 |         let cell : b expr option ref = ref None in
 5 |         let _ : unit expr =
 6 |           << match $r with
...
13 |                        << () >>) (fun q -> cell := Some q) ) >> in
14 |         Option.get !cell
15 |     in
16 |     stash (<< assert false >> : (string, int) eql expr) << "hello" >>.
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]
