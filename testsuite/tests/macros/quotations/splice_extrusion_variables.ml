(* TEST
 ocamlc_byte_exit_status = "2";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Code that mentions several variables of a quotation outside their
   scope is reported with all of them. *)

let a =
  $(let r = ref << 0 >> in
    let _ = << fun x y -> $(r := << x + y >>; << 0 >>) >> in
    !r)
