(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt_byte_exit_status = "2";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A quotation of a value of the unit that one splice stores, and
   another splices, leaves the scope of the value, here a member of a
   submodule that the signature of the submodule hides: the second
   splice does not quote it.  Both compilers report it. *)

$let r : int expr option ref = ref None

module M : sig end = struct
  let x = 1
  let a = $(r := Some << x + 1 >>; << 0 >>)
end

let b = $(Option.get !r)
