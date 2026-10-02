(* TEST
 readonly_files = "splice_chdir_move.ml splice_chdir_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   all_modules = "splice_chdir_move.ml splice_chdir_lib.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I-static . -static-use splice_chdir_move.cmo";
   all_modules = "splice_chdir.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   all_modules = "splice_chdir_move.ml splice_chdir_lib.ml";
   ocamlc.byte;
   compile_only = "false";
   flags = "-I-static . -static-use splice_chdir_move.cmo";
   all_modules = "splice_chdir.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* Compile-time code that changes the working directory does not move
   the files through which the compiler and the static program talk.
   The initialisation of the file given to -static-use moves before the
   runner loads the compile-time part of Splice_chdir_lib, and the
   splice moves again before the static program writes the code of the
   holes, which the compiler reads. *)

let n = $(Splice_chdir_move.move (); Expr.int Splice_chdir_lib.n)
let () = print_int n; print_newline ()
