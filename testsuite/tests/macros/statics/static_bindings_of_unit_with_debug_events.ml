(* TEST
 flags = "-g";
 readonly_files = "static_bindings_of_unit_with_debug_events_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "static_bindings_of_unit_with_debug_events_lib.ml \
     static_bindings_of_unit_with_debug_events.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "static_bindings_of_unit_with_debug_events_lib.ml \
     static_bindings_of_unit_with_debug_events.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A unit compiled with debug events gives its static bindings and its
   generators to the units that use it. *)

module L = Static_bindings_of_unit_with_debug_events_lib

let () = Printf.printf "%d %d\n" $(Expr.int L.k) $(L.g ())
