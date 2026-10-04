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

(* Compile-time code may bind and include a module of the unit that has
   no values.  What it binds is a block: the submodules are named
   afterwards, under a signature that lists them in another order,
   through an include, and through an alias. *)

module M = struct
  module A = struct module C = struct type t = int end end
  module B = struct end
end
module type BA = sig
  module B : sig end
  module A : sig module C : sig type t end end
end
module type S = sig type t end
module type E = sig end

(* A signature that reorders the submodules, then a member of one. *)
$let a =
  let module N = (M : BA) in
  let _ = (module N.A.C : S) in
  let _ = (module N.B : E) in
  1

(* An include, an alias of an included submodule, and a local alias. *)
$let b =
  let module N = struct include M module Z = A end in
  let module K = M in
  let _ = (module N.A.C : S) in
  let _ = (module N.Z.C : S) in
  let _ = (module K.A.C : S) in
  let _ = (module N.B : E) in
  2

(* A member that has a value made at run time, bound for its type under
   a module that has compile-time components. *)
module V = struct
  $let k = 1
  module B = struct module C = struct type t = int let y = 2 end end
end
$let c = let module Q = (V.B.C : sig type t = int end) in (3 : Q.t)

let () =
  Printf.printf "%d %d %d\n" $(Expr.int a) $(Expr.int b) $(Expr.int c)
