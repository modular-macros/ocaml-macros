(* The generators of this unit use others as binding operators.  The
   code that each operator builds mentions a value of this unit, which
   the code built by the generators that use the operator reaches
   through their environments. *)

let bias = 40
let scale = 2

$let[..] ( let* ) x k = let c = k x in << $c + bias >>
$let[..] ( and* ) a b = (a, << $b * scale >>)

(* The application of the operator, written out *)
$let[..] explicit () = ( let* ) << 2 >> Fun.id

$let[..] implicit () = let* x = << 2 >> in x
$let[..] paired () = let* x = << 1 >> and* y = << 3 >> in << $x + $y >>

(* An operator of another module of this unit *)
module Ops = struct
  let offset = 50
  $let[..] ( let+ ) x k = let c = k x in << $c + offset >>
end

$let[..] opened () = let open Ops in let+ x = << 1 >> in x
$let[..] qualified () = Ops.(let+ x = << 2 >> in x)

(* The operator in the argument of a call of another generator, in a
   splice of a quotation, in a generator that another one calls, and
   in a recursive generator *)
let one = 1
$let[..] succ c = << $c + one >>
$let[..] nested () = succ (let* x = << 3 >> in x)
$let[..] in_splice () = << 4 + $(let* x = << 0 >> in x) >>
$let[..] calling () = implicit ()
$let[..] rec count n =
  if n = 0 then << 0 >> else let* x = count (n - 1) in << $x + 1 >>

(* A template whose splices and generators use the operator of this
   unit and an operator of its own body *)
module type S = sig val v : int end

module F $(X : S) = struct
  let base = 10
  $let[..] ( let@ ) x k = let c = k x in << $c + base >>
  let unit_operator = $(let* x = << X.v >> in x)
  let body_operator = $(let@ x = << X.v >> in x)
  $let[..] unit_generator () = let* x = << X.v >> in x
  $let[..] body_generator () = let@ x = << X.v >> in x
end

(* A functor whose body defines an operator and a generator that uses
   it *)
module G (X : S) = struct
  let base = 20
  $let[..] ( let@ ) x k = let c = k x in << $c + base >>
  $let[..] generator () = let@ x = << X.v >> in x
end
