(* TEST
 subdirectories = "order_a order_b";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 all_modules = "order_a/same.ml order_b/same.ml";
 ocamlc.byte;
 flags = "-I-static order_a";
 ocaml;
 check-ocaml-output;
*)

(* A directory added during a session is searched first, before the
   directories given at startup, whichever code its units are for:
   order_b, added with #directory, comes before order_a, given to
   -I-static, and #static_use loads its object.  The unit is available
   to compile-time code because order_a, a directory for compile-time
   code, holds a unit of its name.  Removing order_a withdraws that,
   although the toplevel was started with it. *)

#directory "order_b";;
#static_use "same.cmo";;
module type Interface = module type of Same;;
let read = $(Expr.string Same.dir);;
#remove_directory "order_a";;
let read_again = $(Expr.string Same.dir);;
