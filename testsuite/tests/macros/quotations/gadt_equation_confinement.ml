(* TEST
 expect;
*)

(* An equation of a quoted match holds in the quoted code of its arm and
   in quotations of the arm's splices, not in the splices themselves.
   Whatever the shape through which a splice shares a type with such a
   quotation, the splice cannot use a value at the other side of the
   equation, and code that the equation types is not spliced outside the
   arm. *)

type (_, _) eql = Refl : ('a, 'a) eql
let same_type : 'n -> 'n expr -> unit = fun _ _ -> ()
let lift : 'n -> 'n expr = fun _ -> << assert false >>
type 'x box = { v : 'x }
[%%expect{|
type (_, _) eql = Refl : ('a, 'a) eql
val same_type : 'n -> 'n expr -> unit = <fun>
val lift : 'n -> 'n expr = <fun>
type 'x box = { v : 'x; }
|}]

(* A cell of a module bound in the splice. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( let module M = struct let v = ref None end in
        M.v := Some x;
        same_type (Option.get !M.v) << 0 >>;
        res := Option.get !M.v;
        << () >> ) >> in
  !res
[%%expect{|
Line 7, characters 15-30:
7 |         res := Option.get !M.v;
                   ^^^^^^^^^^^^^^^
Error: This expression has type "a" but an expression was expected of type "int"
|}]

(* A record field. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( (fun y ->
           ignore (y : a box);
           same_type y << { v = 0 } >>;
           res := y.v;
           << () >>) { v = x } ) >> in
  !res
[%%expect{|
Line 7, characters 18-21:
7 |            res := y.v;
                      ^^^
Error: The field access "y.v" has type "a" but an expression was expected of type
         "int"
|}]

(* The argument of a variant tag. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( (fun y ->
           ignore (y : [ `A of a | `B ]);
           same_type y << `A 0 >>;
           (match y with `A n -> res := n | `B -> ());
           << () >>) (`A x) ) >> in
  !res
[%%expect{|
Line 7, characters 40-41:
7 |            (match y with `A n -> res := n | `B -> ());
                                            ^
Error: The value "n" has type "a" but an expression was expected of type "int"
|}]

(* A chain of abbreviations declared in the splice. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( let module M = struct type t = a type u = t end in
        (fun y ->
           ignore (y : M.u);
           same_type y << 0 >>;
           res := y;
           << () >>) x ) >> in
  !res
[%%expect{|
Line 8, characters 18-19:
8 |            res := y;
                      ^
Error: The value "y" has type "M.u" = "a" but an expression was expected of type
         "int"
|}]

(* Two quoted matches. *)
let cast : type a b. (a, b) eql expr -> (b, int) eql expr -> a -> int =
  fun r s x ->
  let res = ref 0 in
  let _ = << match $r with Refl -> match $s with Refl ->
     $( (fun y ->
           ignore (y : a);
           same_type y << 0 >>;
           res := y;
           << () >>) x ) >> in
  !res
[%%expect{|
Line 8, characters 18-19:
8 |            res := y;
                      ^
Error: The value "y" has type "a" but an expression was expected of type "int"
|}]

(* An equation between two rigid types. *)
let cast : type b a. (a, b) eql expr -> a -> b = fun r x ->
  let res : b option ref = ref None in
  let _ = << match $r with Refl ->
     $( (fun y ->
           ignore (y : a);
           same_type y << (assert false : b) >>;
           res := Some y;
           << () >>) x ) >> in
  Option.get !res
[%%expect{|
Line 7, characters 23-24:
7 |            res := Some y;
                           ^
Error: The value "y" has type "a" but an expression was expected of type "b"
|}]

(* A labelled argument. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( (fun ~lab ->
           ignore (lab : a);
           same_type lab << 0 >>;
           res := lab;
           << () >>) ~lab:x ) >> in
  !res
[%%expect{|
Line 7, characters 18-21:
7 |            res := lab;
                      ^^^
Error: The value "lab" has type "a" but an expression was expected of type "int"
|}]

(* A weak type variable of the splice. *)
let cast : type a. (a, int) eql expr -> a -> int = fun r x ->
  let res = ref 0 in
  let _ = << match $r with Refl ->
     $( let cell = ref [] in
        let push = fun v -> cell := v :: !cell in
        push x;
        same_type (List.hd !cell) << 0 >>;
        res := List.hd !cell;
        << () >> ) >> in
  !res
[%%expect{|
Line 8, characters 15-28:
8 |         res := List.hd !cell;
                   ^^^^^^^^^^^^^
Error: This expression has type "a" but an expression was expected of type "int"
|}]

(* Code built through a record type that the equation relates, kept and
   spliced outside the arm. *)
let n : int =
  $(let stash : type a b. (a, b) eql expr -> a expr -> b expr = fun r c ->
      let cell : b expr option ref = ref None in
      let _ : unit expr =
        << match $r with Refl ->
           $( (fun k ->
                 ignore (k : b box expr -> unit);
                 k << { v = (assert false : a) } >>;
                 cell := None;
                 k << { v = $c } >>;
                 << () >>) (fun q -> cell := Some << ($q).v >>) ) >> in
      Option.get !cell
    in
    stash (<< assert false >> : (string, int) eql expr) << "hello" >>)
[%%expect{|
Lines 2-14, characters 4-69:
 2 | ....let stash : type a b. (a, b) eql expr -> a expr -> b expr = fun r c ->
 3 |       let cell : b expr option ref = ref None in
 4 |       let _ : unit expr =
 5 |         << match $r with Refl ->
 6 |            $( (fun k ->
...
11 |                  << () >>) (fun q -> cell := Some << ($q).v >>) ) >> in
12 |       Option.get !cell
13 |     in
14 |     stash (<< assert false >> : (string, int) eql expr) << "hello" >>.
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]
