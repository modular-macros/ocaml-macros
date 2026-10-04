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

(* In the body of a functor of a template's body, a quotation of the
   parameter of the functor that one splice stores, and another
   splices, leaves the scope of what the second splice quotes.  Both
   compilers report it, with the application that evaluated the
   splice. *)

$let r : int expr option ref = ref None

module T $(X : sig end) = struct
  module F (Y : sig val w : int end) = struct
    let a = $(r := Some << Y.w + 1 >>; << 0 >>)
    let b = $(Option.get !r)
  end
end

module M = T$(struct end)
