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

(* Compile-time code that changes the working directory and then fails
   is reported at its splice, as any failure of compile-time code is:
   the static program writes the failure where the compiler reads it. *)

let n =
  $(if not (Sys.file_exists "moved") then Sys.mkdir "moved" 0o755;
    Sys.chdir "moved";
    (failwith "after a change of directory" : int expr))
