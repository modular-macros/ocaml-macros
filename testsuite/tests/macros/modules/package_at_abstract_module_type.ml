(* TEST
 flags = "-w -a";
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

(* A package may be built at a module type that is abstract where it is
   built: in run-time code, of any module; in compile-time code, of a
   module that compile-time code has, here an unpacked package. *)

module G (X : sig module type S module B : S end) = struct
  let p = (module X.B : X.S)
  $let repack (q : (module X.S)) =
    let module Q = (val q) in (module Q : X.S)
end

module A = struct
  module type S = sig val v : int end
  module B = struct let v = 41 end
end

module H = G (A)

module N = (val H.p : A.S)

$let q = H.repack (module struct let v = 41 end : A.S)
$let w = let module M = (val q : A.S) in M.v + 1

let () = Printf.printf "%d %d\n" (N.v + 1) $(Expr.int w)
