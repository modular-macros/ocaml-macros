(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 all_modules = "lib/counter.ml";
 compile_only = "true";
 ocamlc.byte;
 script = "mkdir lib_copy";
 script;
 script = "cp lib/counter.cmi lib/counter.cmo lib_copy";
 script;
 ocaml;
 check-ocaml-output;
*)

(* Removing a directory withdraws what it contributed: the phrases that
   follow may no longer use its units in the code for which it was,
   unless another directory still in the search path provides them for
   that code.  Code already loaded stays loaded, and a function entered
   before the removal still runs.  lib_copy holds a copy of the unit of
   lib. *)

(* With lib for run-time code only, compile-time code may not use the
   unit. *)
#directory "lib";;
$let control = Counter.next ();;
#remove_directory "lib";;

(* Nor may it once lib, added with #static_dir, is removed, and when it
   is added again with #directory alone. *)
#static_dir "lib";;
#static_use "counter.cmo";;
$let before = Counter.next ();;
$let next () = Counter.next ();;
#remove_directory "lib";;
$let after = Counter.next ();;
$let kept = next ();;
#directory "lib";;
$let after = Counter.next ();;

(* lib_copy, for compile-time code, still provides the unit to
   compile-time code when lib, added again for both kinds of code, is
   removed, and compile-time code reads the copy loaded before.
   Run-time code may no longer use the unit. *)
#static_dir "lib_copy";;
#static_dir "lib";;
#remove_directory "lib";;
$let again = Counter.next ();;
let at_run_time = Counter.next ();;
