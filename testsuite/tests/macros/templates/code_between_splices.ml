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

(* A quotation of a parameter of a template that one splice of the body
   stores, and another splices, leaves the scope of what the second
   splice quotes, as a quotation of a value of a unit does: the second
   splice does not quote the parameter.  Both compilers report it, with
   the application that evaluated the splice. *)

$let r : int expr option ref = ref None

module T $(X : sig val v : int end) = struct
  let a = $(r := Some << X.v + 1 >>; << 0 >>)
  let b = $(Option.get !r)
end

module M = T$(struct let v = 1 end)
