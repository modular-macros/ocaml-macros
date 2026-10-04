(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A template whose body is a module of its parameter, the parameter
   having no compile-time components: the body has no compile-time part,
   and an application passes no compile-time block to read it from. *)
module type Pure = sig val b : int val a : int end
module type Outer = sig module N : Pure end
module A = struct module N = struct let b = 17 let a = 42 end end

module Sub $(P : Outer) = P.N
module R1 = Sub$(A)

(* Under a constraint, and as the argument of a functor. *)
module Constrained $(P : Outer) = (P.N : sig val a : int end)
module R2 = Constrained$(A)

module Succ (X : sig val a : int end) = struct let a = X.a + 1 end
module Applied $(P : Outer) = Succ(P.N)
module R3 = Applied$(A)

(* Given a signature that narrows its result. *)
module View = (Sub : $(P : Outer) -> sig val a : int end)
module R4 = View$(A)

(* The argument has a compile-time component that the parameter hides. *)
module B = struct $let k = 1 module N = struct let b = 17 let a = 29 end end
module R5 = Sub$(B)

let () = Printf.printf "%d %d %d %d %d\n" R1.a R2.a R3.a R4.a R5.a
