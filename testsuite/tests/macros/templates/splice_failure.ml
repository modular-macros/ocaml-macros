(* TEST
 readonly_files = "splice_failure_lib.ml splice_failure_client.ml \
   splice_failure_nested.ml";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc_byte_exit_status = "2";
   module = "splice_failure.ml";
   ocamlc.byte;
   ocamlc_byte_exit_status = "0";
   module = "splice_failure_lib.ml";
   ocamlc.byte;
   ocamlc_byte_exit_status = "2";
   module = "splice_failure_client.ml";
   ocamlc.byte;
   module = "splice_failure_nested.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   ocamlopt_byte_exit_status = "2";
   module = "splice_failure.ml";
   ocamlopt.byte;
   ocamlopt_byte_exit_status = "0";
   module = "splice_failure_lib.ml";
   ocamlopt.byte;
   ocamlopt_byte_exit_status = "2";
   module = "splice_failure_client.ml";
   ocamlopt.byte;
   module = "splice_failure_nested.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A splice of a template's body that raises is reported at the splice,
   as a splice of the unit is, with the template application that
   evaluated it as a sub-location.  Here the second application of a
   template of the unit; in [Splice_failure_client] an application of a
   template of another unit, coerced by a signature, whose splice is in
   that unit's source; in [Splice_failure_nested] an application of a
   template whose body applies the failing one. *)

module F $(X : sig $val n : int end) = struct
  let v = $(if X.n > 1 then failwith "too big" else Expr.int X.n)
end
module A = F$(struct $let n = 1 end)
module B = F$(struct $let n = 2 end)
