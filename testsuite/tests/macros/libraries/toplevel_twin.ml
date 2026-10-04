(* TEST
 subdirectories = "lib";
 readonly_files = "twin_next.ml twin_tens.ml toplevel_twin_batch.ml";
 setup-ocamlc.byte-build-env;
 all_modules = "lib/counter.ml";
 compile_only = "true";
 ocamlc.byte;
 all_modules = "twin_next.ml twin_tens.ml toplevel_twin_batch.ml";
 flags = "-I-static lib -static-use counter.cmo";
 ocamlc.byte;
 all_modules = "toplevel_twin_batch.cmo";
 program = "${test_build_directory}/toplevel_twin_batch.byte";
 compile_only = "false";
 flags = "";
 ocamlc.byte;
 run;
 check-program-output;
 ocaml;
 check-ocaml-output;
*)

(* The compile-time part of a unit, which #load loads with the unit,
   uses the copies of units loaded for compile-time code, as in batch
   compilation it uses the files given to -static-use, and so do the
   compile-time parts that it requires.  Compile-time code that calls
   Counter.next directly, through Twin_next, and through Twin_tens,
   which calls Twin_next, counts on one counter, as it does in
   toplevel_twin_batch.ml.  The copy of Counter loaded for run-time code
   keeps its own count. *)

#static_dir "lib";;
#directory "lib";;
#load "counter.cmo";;

(* A compile-time part that requires a unit not loaded for compile-time
   code is not loaded: the copy loaded for run-time code does not serve
   it, and the #load names the unit with the hint of #static_use. *)
#load "twin_next.cmo";;

#static_use "counter.cmo";;
#load "twin_tens.cmo";;
let first = $(Expr.int (Counter.next ()));;
let second = $(Expr.int (Twin_next.next ()));;
let third = $(Expr.int (Twin_tens.tens ()));;
let fourth = $(Expr.int (Counter.next ()));;
let run_time = Counter.next ();;
