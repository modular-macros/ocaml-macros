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

(* Compile-time code may not pack a module made at run time at a module
   type that is abstract where the pack is written: the type may have
   values, which are not available at compile time. *)

module G (X : sig module type S module B : S end) = struct
  $let p = (module X.B : X.S)
end
