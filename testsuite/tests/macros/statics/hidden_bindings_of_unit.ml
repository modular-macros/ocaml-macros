(* TEST
 readonly_files = "hidden_bindings_lib.mli hidden_bindings_lib.ml";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 all_modules = "hidden_bindings_lib.mli hidden_bindings_lib.ml";
 ocamlc.byte;
 all_modules = "hidden_bindings_of_unit.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A static binding that the interface of a unit hides has no name in
   another unit, though the compile-time object of its unit holds it
   for the unit's own splices: the generators that the interface shows
   are used, and the hidden binding of a submodule cannot be named. *)

let visible =
  $(Hidden_bindings_lib.reveal ()) + $(Hidden_bindings_lib.Inner.shown ())

let hidden = $(Expr.int Hidden_bindings_lib.Inner.also_secret)
