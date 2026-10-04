(* TEST
 flags = "-bin-annot";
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

(* A unit is compiled with its typed tree saved: quotations and splices,
   functors, a template and a mixed functor coerced inside a structure,
   a unit application and an effect handler. *)

$let c = << 1 >>
$let f x = << $x + 1 >>

module M : sig
  module F : functor (X : sig type t val x : int end) -> sig end
  module T : $(X : sig type t val x : int end) -> sig end
  module X : functor (X : sig type t val x : int end) -> sig $val s : int end
end = struct
  module F (X : sig type t end) = struct end
  module T $(X : sig type t end) = struct end
  module X (X : sig type t end) = struct let y = 0 $let s = 3 end
end
module A = M.X (struct type t let x = 0 end)

module G () = struct let v = 4 end
module N = G ()

type _ Effect.t += E : int Effect.t
let h g =
  match g () with v -> v | effect E, k -> Effect.Deep.continue k 1

let () =
  Printf.printf "%d %d %d %d %d\n"
    $(c) $(f << 1 >>) $(Expr.int A.s) N.v (h (fun () -> Effect.perform E + 1))
