(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Modules with compile-time components, ascribed to signatures that
   drop some of their run-time components: a signature that declares a
   module type, functor members, aliases, and mixed functors with an
   anonymous or a unit parameter.  The static bindings that the
   signatures keep are read by splices. *)

module M : sig
  module type S = sig end
  val x : int
  $val s : int
end = struct
  module type S = sig end
  let y = 0
  let x = 1
  $let s = 2
end

module N = struct let a = 5 $let b = 6 end
module P : sig
  module F : functor (X : sig end) -> sig end
  module L : sig $val b : int end
  module K : sig val a : int end
  $val s : int
end = struct
  module F (X : sig end) = struct let y = 1 end
  module L = N
  module K = N
  let z = 0
  $let s = 7
end

module G : functor (_ : sig end) -> sig $val s : int end =
  functor (_ : sig end) -> struct let x = 1 $let s = 3 end
module A = G (struct end)

module H () = struct let x = 1 $let s = 4 end
module U : functor () -> sig $val s : int end = H
module B = U ()

let () =
  Printf.printf "%d %d\n" M.x $(Expr.int M.s);
  Printf.printf "%d %d %d\n" $(Expr.int P.L.b) P.K.a $(Expr.int P.s);
  Printf.printf "%d %d\n" $(Expr.int A.s) $(Expr.int B.s)
