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

(* A quotation of a value of a recursive definition that one splice of
   the definition stores, and another splices, leaves the scope of the
   value: both compilers report it. *)

type t = { v : int; next : t }

$let r : t expr option ref = ref None

let rec f = fun () -> $(r := Some << d >>; << () >>)
and c = { v = 3; next = $(Option.get !r) }
and d = { v = 4; next = c }

let () = print_int c.next.next.next.v; print_newline ()
