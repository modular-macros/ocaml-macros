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

(* A quotation of a value of a recursive definition of a template's body
   that one splice of the definition stores, and another splices at the
   level of the definitions, leaves the scope of what the second splice
   quotes: the code would read the value while it is defined.  Both
   compilers report it. *)

$let r : string expr option ref = ref None

module T $(X : sig end) = struct
  let rec f = fun () -> $(r := Some << g () >>; << "a" >>)
  and g = let n = $(Option.get !r) in fun () -> n
  let v = g () ^ f ()
end

module M = T$(struct end)

let () = print_string M.v; print_newline ()
