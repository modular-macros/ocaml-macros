(* TEST
 expect;
*)

(* An equation of a match in quoted code does not hold in a splice of the
   arm.  The code that a splice of the arm builds may have a type that
   the equation makes equal to the type expected of it; the types of the
   splice's own values stay what they are. *)

type (_, _) eql = Refl : ('a, 'a) eql
let lift : 'n -> 'n expr = fun _ -> << assert false >>
[%%expect {|
type (_, _) eql = Refl : ('a, 'a) eql
val lift : 'n -> 'n expr = <fun>
|}]

let ok : type a. (a, int) eql expr -> a list -> int list expr = fun r x ->
  << match $r with Refl -> 0 :: $(lift x) >>
[%%expect {|
val ok : ('a, int) eql expr -> 'a list -> int list expr = <fun>
|}]

(* A value of the splice whose code is spliced where the equation gives
   it another type. *)
let cast : type a. (a, int) eql expr -> a list -> int list = fun r x ->
  let res : int list ref = ref [] in
  let _ = << match $r with Refl ->
     $( let cell = ref None in
        cell := Some x;
        ignore << 0 :: $(lift (Option.get !cell)) >>;
        res := Option.get !cell;
        << () >> ) >> in
  !res
[%%expect {|
Line 7, characters 15-31:
7 |         res := Option.get !cell;
                   ^^^^^^^^^^^^^^^^
Error: This expression has type "a list" but an expression was expected of type
         "int list"
       Type "a" is not compatible with type "int"
|}]

(* A code value spliced where the equation gives it another type. *)
let cast : type a. (a, int) eql expr -> a expr -> int expr = fun r c ->
  let res : int expr ref = ref << 0 >> in
  let _ = << match $r with Refl ->
     $( let cell = ref None in
        cell := Some c;
        ignore << 1 + $(Option.get !cell) >>;
        res := Option.get !cell;
        << () >> ) >> in
  !res
[%%expect {|
Line 7, characters 15-31:
7 |         res := Option.get !cell;
                   ^^^^^^^^^^^^^^^^
Error: This expression has type "a expr" but an expression was expected of type
         "int expr"
       Type "a" is not compatible with type "int"
|}]
