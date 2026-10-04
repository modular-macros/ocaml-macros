(* TEST
 flags = "-c -dmacros-object -dno-unique-ids -dno-locations";
 readonly_files = "object_of_hidden_static_bindings.mli";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "object_of_hidden_static_bindings.mli";
   ocamlc.byte;
   all_modules = "object_of_hidden_static_bindings.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "object_of_hidden_static_bindings.mli";
   ocamlopt.byte;
   all_modules = "object_of_hidden_static_bindings.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A unit whose interface shows no compile-time component has a
   compile-time object for its static bindings, whose block has the
   size of the interface's and a placeholder in each of its fields,
   whatever the structure binds: here the interface shows two aliases
   that the structure does not store, and hides the module of the
   static binding. *)

module A = struct end
module V = A
module W = A
module O = (struct $let s = 1 end : sig end)
