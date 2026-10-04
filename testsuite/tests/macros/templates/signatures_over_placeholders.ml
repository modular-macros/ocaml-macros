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

(* A signature given to a module whose type has no compile-time
   components reorders or drops run-time components only, and nothing
   of the module is read at compile time: an application of a template
   whose result has none, a functor in place whose body applies such a
   template, and a structure whose member is a functor that returns a
   template. *)

module J $(P : sig end) = struct let u = 1 let b = 2 end
module Empty = struct end
module R = (J$(Empty) : sig val u : int end)

module U =
  ((functor (P : sig val k : int val d : int end) -> struct
      module R = J$(Empty)
      module L = struct module K = P end
    end) :
     functor (P : sig val k : int val d : int end) ->
     sig module R : sig end module L : sig module K : sig val k : int end end
     end)
module A = struct let d = 17 let k = 42 end
module V = U (A)

module One = struct let t = 1 end
module M =
  (struct
     module F (P : sig end) =
       functor $(Q : sig val k : int end) -> struct
         let r = Q.k
         let w = One.t
       end
   end :
   sig
     module F : functor (P : sig end) ->
       functor $(Q : sig val d : int val k : int end) ->
       sig val w : int val r : int end
   end)
module W = M.F (Empty)
module X = W$(A)

let two = $(<< 2 >>)
let () = Printf.printf "%d %d %d %d %d\n" R.u two V.L.K.k X.r X.w
