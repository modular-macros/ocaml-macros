(* TEST
 ocamlc_byte_exit_status = "2";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A module bound in an expression may not have compile-time
   components: nor may it include them and hide them by a signature. *)

module N = struct $let s = 6 end
let n =
  let module M = (struct include N let y = $(Expr.int s) end : sig end) in
  0
