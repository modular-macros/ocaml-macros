(* TEST
 expect;
*)

(* A compile-time constructor of a module is refused in run-time code,
   whether or not a later constructor of a variant type in the module
   has its name. *)

module M = struct type t = .. type t += $A end
let f () : M.t = M.A
[%%expect{|
module M : sig type t = .. type t += $A end
Line 2, characters 17-20:
2 | let f () : M.t = M.A
                     ^^^
Error: The constructor "M.A" is declared in compile-time code,
       but this use is at run time.
|}]

module N = struct type t = .. type t += $A type u = A end
let f () : N.t = N.A
[%%expect{|
module N : sig type t = .. type t += $A type u = A end
Line 2, characters 17-20:
2 | let f () : N.t = N.A
                     ^^^
Error: The constructor "N.A" is declared in compile-time code,
       but this use is at run time.
|}]

let g (x : N.t) = match x with N.A -> 1 | _ -> 0
[%%expect{|
Line 1, characters 31-34:
1 | let g (x : N.t) = match x with N.A -> 1 | _ -> 0
                                   ^^^
Error: The constructor "N.A" is declared in compile-time code,
       but this use is at run time.
|}]

module E = struct exception $Stop type u = Stop end
let h () = raise E.Stop
[%%expect{|
module E : sig exception $Stop type u = Stop end
Line 2, characters 17-23:
2 | let h () = raise E.Stop
                     ^^^^^^
Error: The constructor "E.Stop" is declared in compile-time code,
       but this use is at run time.
|}]

(* The same through the signature of a parameter. *)
type w = ..
module type S = sig type w += $A type u = A end
module T $(X : S) = struct
  let f (x : w) = match x with X.A -> 1 | _ -> 0
end
[%%expect{|
type w = ..
module type S = sig type w += $A type u = A end
Line 4, characters 31-34:
4 |   let f (x : w) = match x with X.A -> 1 | _ -> 0
                                   ^^^
Error: The constructor "X.A" is declared in compile-time code,
       but this use is at run time.
|}]

(* The variant's own constructor is a run-time one. *)
let u : N.u = N.A
[%%expect{|
val u : N.u = N.A
|}]
