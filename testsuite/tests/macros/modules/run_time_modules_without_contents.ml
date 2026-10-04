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

(* Compile-time code may bind and pack a module made at run time when
   what it binds or packs has no run-time contents: types alone, or
   nothing.  Nothing is read from such a module. *)

module N = struct
  type t = int
  let x = 1
  module I = struct type u = string let y = 2 end
end
module E = struct end
module type U = sig type u end

$let a = let module Q = (N : sig type t = int end) in (3 : Q.t)
$let b = let module R = (N.I : sig type u = string end) in ("b" : R.u)
$let p = (module N.I : U)
$let c = let module P = (val p) in 7
$let d = let module Q = (E : sig end) in 4

let () =
  Printf.printf "%d %s %d %d %d\n"
    $(Expr.int a) $(Expr.string b) $(Expr.int c) $(Expr.int d) N.x
