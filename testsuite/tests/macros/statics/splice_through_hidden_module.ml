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

(* A splice reads a static value through a module of its structure
   that the signature of the structure hides, however the module is
   made: a module under a signature, an included module, the parameter
   of a template, the result of a functor. *)
module A = struct $let h = << 1 >> end
module J = (struct
    module L = (A : sig $val h : int expr end)
    let a = $(L.h)
  end : sig val a : int end)

module I = (struct include A let a = $(h) end : sig val a : int end)

module T $(P : sig $val w : int expr -> int expr end) =
  (struct module K = P let a = $(K.w << 2 >>) end : sig val a : int end)
module W = struct $let w x = << $x + 10 >> end
module R = T$(W)

module F (X : sig end) = struct $let h = << 3 >> end
module E = struct end
module G =
  (struct module N = F (E) let a = $(N.h) end : sig val a : int end)

let () = Printf.printf "%d %d %d %d\n" J.a I.a R.a G.a
