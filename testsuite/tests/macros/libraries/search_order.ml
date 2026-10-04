(* TEST
 subdirectories = "order_a order_b";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 all_modules = "order_a/same.ml order_b/same.ml";
 ocamlc.byte;
 all_modules = "search_order.ml";
 flags = "-I-static order_a -I-static order_b -static-use same.cmo";
 ocaml;
 flags = "-I-static order_a -I-static order_b -static-use same.cmo -i";
 ocamlc.byte;
 flags = "-I-static order_a -I-static order_b -static-use same.cmo";
 ocamlc.byte;
 commandline = "-depend -slash -one-line -I-static order_a -I-static order_b \
                search_order.ml";
 ocamlc.byte;
 commandline = "";
 compiler_reference =
   "${test_source_directory}/search_order.static_static.reference";
 check-ocaml-output;
 flags = "-I order_a -I-static order_b -static-use same.cmo";
 ocaml;
 flags = "-I order_a -I-static order_b -static-use same.cmo -i";
 ocamlc.byte;
 flags = "-I order_a -I-static order_b -static-use same.cmo";
 ocamlc.byte;
 commandline = "-depend -slash -one-line -I order_a -I-static order_b \
                search_order.ml";
 ocamlc.byte;
 commandline = "";
 compiler_reference =
   "${test_source_directory}/search_order.run_static.reference";
 check-ocaml-output;
 flags = "-I-static order_a -I order_b -static-use same.cmo";
 ocaml;
 flags = "-I-static order_a -I order_b -static-use same.cmo -i";
 ocamlc.byte;
 flags = "-I-static order_a -I order_b -static-use same.cmo";
 ocamlc.byte;
 commandline = "-depend -slash -one-line -I-static order_a -I order_b \
                search_order.ml";
 ocamlc.byte;
 commandline = "";
 compiler_reference =
   "${test_source_directory}/search_order.static_run.reference";
 check-ocaml-output;
*)

(* The same options mean the same search in the toplevel, in batch
   compilation and in ocamldep: the directories given to -I come first,
   then those given to -I-static, each in the order given.  The unit
   Same is defined in order_a and in order_b, with a value only_in_ of
   its directory, so that the interface shows the directory of the file
   found, and the string that compile-time code reads shows that of the
   object loaded for it, by the toplevel at startup and by the static
   link.  For each arrangement this file is entered in the toplevel,
   typed with -i, compiled, and given to ocamldep, with the same
   options.  In each, compile-time code may use the unit found, since a
   directory for compile-time code holds a unit of its name: with
   -I-static order_a -I order_b, that is the unit of order_b. *)

module type Interface = module type of Same;;
let read =
  $(print_endline ("compile-time code reads " ^ Same.dir);
    Expr.string Same.dir);;
