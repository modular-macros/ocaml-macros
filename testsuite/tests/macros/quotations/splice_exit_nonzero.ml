(* TEST
 ocamlc_byte_exit_status = "2";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Compile-time code that ends the compilation with a failing status:
   the status is reported, and the objects of the static program and of
   the compile-time part, with the object list, are kept for inspection. *)
let a = $(exit 3)
