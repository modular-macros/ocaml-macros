(* TEST
 expect;
*)

(* A type that a splice in the arm of a quoted match shares with the arm
   cannot be changed through the arm's equation, which does not hold in
   the splice.  When the arm would need to change such a type through the
   equation, the program is refused as ambiguous, as a type from outside
   a match case is; an annotation that gives the type resolves it. *)

type (_, _) eql = Refl : ('a, 'a) eql
let lift : 'n -> 'n expr = fun _ -> << assert false >>
[%%expect{|
type (_, _) eql = Refl : ('a, 'a) eql
val lift : 'n -> 'n expr = <fun>
|}]

(* The result of a splice, of a type not yet known, used at [a] and then
   at [int]. *)
let f : type a. (a, int) eql expr -> int expr = fun r ->
  << match $r with
     | Refl -> let z = $(lift (assert false)) in ignore (z : a); z + 1 >>
[%%expect{|
Line 3, characters 65-66:
3 |      | Refl -> let z = $(lift (assert false)) in ignore (z : a); z + 1 >>
                                                                     ^
Error: The value "z" has type "a" = "int" but an expression was expected of type
         "int"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
       Hint (manual section 7.2): A type annotation may resolve the ambiguity,
       either on this expression or the whole function.
|}]

let f : type a. (a, int) eql expr -> int expr = fun r ->
  << match $r with
     | Refl -> let z : a = $(lift (assert false)) in z + 1 >>
[%%expect{|
val f : ('a, int) eql expr -> int expr = <fun>
|}]

(* An open variant from a splice, matched in the arm at [a array] and used
   at [float array]. *)
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with
     | Refl ->
         match $(lift (`A [| x |])) with
         | `A w -> ignore (w.(0) +. 1.0) >>
[%%expect{|
Line 5, characters 27-32:
5 |          | `A w -> ignore (w.(0) +. 1.0) >>
                               ^^^^^
Error: This expression has type "a" = "float"
       but an expression was expected of type "float"
       This instance of "float" is ambiguous:
       it would escape the scope of its equation
       Hint (manual section 7.2): A type annotation may resolve the ambiguity,
       either on this expression or the whole function.
|}]

let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with
     | Refl ->
         match ($(lift (`A [| x |])) : [ `A of a array ]) with
         | `A w -> ignore (w.(0) +. 1.0) >>
[%%expect{|
val f : ('a, float) eql expr -> 'a -> unit expr = <fun>
|}]

(* An open variant from a splice in a quotation of a splice of the arm,
   matched there and used at [int]. *)
let f : type a. (a, int) eql expr -> a -> unit expr = fun r x ->
  << match $r with
     | Refl ->
         $(let cell = ref None in
           cell := Some (`A x);
           ignore << match $(lift (Option.get !cell)) with `A n -> n + 1 >>;
           << () >>) >>
[%%expect{|
Line 6, characters 67-68:
6 |            ignore << match $(lift (Option.get !cell)) with `A n -> n + 1 >>;
                                                                       ^
Error: The value "n" has type "a" = "int" but an expression was expected of type
         "int"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
       Hint (manual section 7.2): A type annotation may resolve the ambiguity,
       either on this expression or the whole function.
|}]

let f : type a. (a, int) eql expr -> a -> unit expr = fun r x ->
  << match $r with
     | Refl ->
         $(let cell = ref None in
           cell := Some (`A x);
           ignore << match ($(lift (Option.get !cell)) : [ `A of a ]) with
                     | `A n -> n + 1 >>;
           << () >>) >>
[%%expect{|
val f : ('a, int) eql expr -> 'a -> unit expr = <fun>
|}]
