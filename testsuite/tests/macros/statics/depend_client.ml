(* TEST
 readonly_files = "depend_producer.mli depend_producer.ml";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   all_modules = "depend_producer.mli depend_producer.ml";
   ocamlc.byte;
   commandline = "-depend -slash -one-line depend_client.ml";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/depend_client.reference";
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   all_modules = "depend_producer.mli depend_producer.ml";
   ocamlopt.byte;
   commandline = "-depend -slash -one-line depend_client.ml";
   ocamlopt.byte;
   compiler_reference = "${test_source_directory}/depend_client.reference";
   check-ocamlopt.byte-output;
 }
*)

(* ocamldep gives a unit that uses the compile-time part of another unit
   the dependencies of an ordinary use, on the interface in bytecode:
   none on the compile-time object of that unit,
   depend_producer$macros.cmo, which the compilation of this one reads.
   A build that follows these dependencies does not compile this unit
   again when the value of n changes: a limitation, which this test
   pins. *)

let () = Printf.printf "%d\n" $(Expr.int Depend_producer.n)
