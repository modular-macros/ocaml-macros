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

(* A functor written in place under two signatures in turn.  Its body
   has a static binding, which the first signature hides, and a module
   bound to the parameter, which the second narrows.  The splice makes
   the compilation run the compile-time part of the unit. *)
let two = $(<< 2 >>)
module U =
  (((functor (P : sig val k : int val d : int end) -> struct
       module L = struct $let e = 1 module K = P end
     end) :
      functor (P : sig val d : int val k : int end) ->
      sig module L : sig module K : sig val k : int val d : int end end end) :
     functor (P : sig val d : int val k : int end) ->
     sig module L : sig module K : sig val k : int end end end)
module A = struct let d = 17 let k = 42 end
module R = U(A)

let () = Printf.printf "%d %d\n" two R.L.K.k
