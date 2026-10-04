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

(* A template that is the result of a functor, the functor given a
   signature: the template's argument and result are coerced as those
   of a template given a signature itself. *)
module A = struct let b = 17 let a = 42 end
module F (P : sig end) =
  functor $(Q : sig val a : int end) -> struct let r = Q.a end
module U =
  (F : functor (P : sig end) ->
       functor $(Q : sig val b : int val a : int end) -> sig val r : int end)
module R = U(struct end)
module X = R$(A)

(* The body of the template names a module of the unit. *)
module One = struct let t = 1 end
module G (P : sig end) $(Q : sig end) = struct let w = One.t end
module V =
  (G : functor (P : sig end) ->
       functor $(Q : sig val e : int end) -> sig val w : int end)
module S = V(struct end)
module Y = S$(struct let e = 2 end)

let () = Printf.printf "%d\n%d\n" X.r Y.w
