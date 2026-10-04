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

(* A package that compile-time code makes of a module of the unit is a
   block throughout: when it is unpacked, each of its submodules is
   named, those that have no compile-time components too. *)

module type S = sig type t end
module type E = sig end

(* A module with no values, packed as it is: a submodule of the
   unpacked module is packed in turn. *)
module M = struct module A = struct module C = struct end end end
module type AS = sig module A : sig module C : sig end end end
$let p = (module M : AS)
$let a = let module N = (val p : AS) in let _ = (module N.A.C : E) in 1

(* A module that has compile-time components, a compile-time
   constructor among them, and a member that has none; the package
   leaves out a functor and a value made at run time. *)
module K = struct
  $let k = 5
  exception $Stop of int
  module F (X : sig end) = struct let z = 1 end
  module B = struct
    module C = struct end
    module D = struct type t = int end
  end
  let x = 9
end
module type KB = sig
  val k : int
  exception Stop of int
  module B : sig module D : sig type t end module C : sig end end
end
$let q = (module K : KB)
$let b =
  let module N = (val q : KB) in
  let _ = (module N.B.D : S) in
  try raise (N.Stop N.k) with K.Stop n -> n + 1

(* The member alone, at a signature that reorders its submodules. *)
module type DC = sig module D : sig type t end module C : sig end end
$let r = (module K.B : DC)
$let c = let module N = (val r : DC) in let _ = (module N.D : S) in 7

(* A module all of whose submodules have compile-time components. *)
module W = struct
  $let k = 10
  module A = struct $let j = 20 module I = struct $let i = 30 end end
end
module type WS = sig
  val k : int
  module A : sig val j : int module I : sig val i : int end end
end
$let w = (module W : WS)
$let d = let module N = (val w : WS) in N.k + N.A.j + N.A.I.i

let () =
  Printf.printf "%d %d %d %d %d\n"
    $(Expr.int a) $(Expr.int b) $(Expr.int c) $(Expr.int d) K.x
