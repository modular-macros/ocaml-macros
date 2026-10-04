(* TEST
 readonly_files = "binding_operators_lib.ml";
 setup-ocamlc.byte-build-env;
 module = "binding_operators_lib.ml";
 compile_only = "true";
 ocamlc.byte;
 flags = "-I .";
 ocaml;
 check-ocaml-output;
*)

(* The generators of a unit loaded in the toplevel that use binding
   operators build code that reaches the values of their unit. *)

#load "binding_operators_lib.cmo";;
let implicit = $(Binding_operators_lib.implicit ());;
let paired = $(Binding_operators_lib.paired ());;
let qualified = $(Binding_operators_lib.qualified ());;
let calling = $(Binding_operators_lib.calling ());;
