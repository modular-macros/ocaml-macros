(* TEST
 expect;
*)

(* The wildcard is parsed as an expression and as a module expression,
   for a preprocessor to replace.  It is refused in a quotation, in a
   splice, in a generator and as the argument of a template, as it is
   elsewhere. *)

let c = << _ >>
[%%expect {|
Line 1, characters 11-12:
1 | let c = << _ >>
               ^
Error: Uninterpreted expression wildcard "_".
|}]

let c = << 1 + $(_) >>
[%%expect {|
Line 1, characters 17-18:
1 | let c = << 1 + $(_) >>
                     ^
Error: Uninterpreted expression wildcard "_".
|}]

let x = $(_)
[%%expect {|
Line 1, characters 10-11:
1 | let x = $(_)
              ^
Error: Uninterpreted expression wildcard "_".
|}]

$let[..] g () = _
[%%expect {|
Line 1, characters 16-17:
1 | $let[..] g () = _
                    ^
Error: Uninterpreted expression wildcard "_".
|}]

$let s = _
[%%expect {|
Line 1, characters 9-10:
1 | $let s = _
             ^
Error: Uninterpreted expression wildcard "_".
|}]

module type S = sig val x : int end
module F $(X : S) = struct let y = X.x end
[%%expect {|
module type S = sig val x : int end
module F : $(X : S) -> sig val y : int end
|}]

module A = F$(_)
[%%expect {|
Line 1, characters 14-15:
1 | module A = F$(_)
                  ^
Error: Uninterpreted module wildcard "_".
|}]
