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

(* Compile-time code of a template's body may pack the parameter, which
   has compile-time components and a member that has none, unpack the
   package and name a submodule of that member. *)

module type KA = sig
  val k : int
  module A : sig module C : sig end end
end
module type E = sig end

module T $(X : sig
               $val k : int
               module A : sig module C : sig end end
               val n : int
             end) = struct
  $let p = (module X : KA)
  $let q =
    let module N = (val p : KA) in
    let _ = (module N.A.C : E) in
    N.k
  let r = $(Expr.int q) + X.n
end

module H =
  T$(struct
       $let k = 4
       module A = struct module C = struct end end
       let n = 2
     end)

let () = print_int H.r; print_newline ()
