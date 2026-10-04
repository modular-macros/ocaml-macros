(* TEST
 readonly_files = "reload_lib.mli reload_lib.ml.in reload_user.ml reload.sh";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 all_modules = "reload_lib.mli";
 ocamlc.byte;
 script = "sh reload.sh source 1";
 script;
 all_modules = "reload_lib.ml";
 ocamlc.byte;
 script = "sh reload.sh keep 1";
 script;
 script = "sh reload.sh source 2";
 script;
 ocamlc.byte;
 script = "sh reload.sh keep 2";
 script;
 all_modules = "reload_user.ml";
 flags = "-I v2";
 ocamlc.byte;
 script = "sh reload.sh user";
 script;
 all_modules = "v1/reload_user.cmo v1/reload_lib.cmo";
 program = "v1/reload_pair.cma";
 compile_only = "false";
 flags = "-a";
 ocamlc.byte;
 all_modules = "v2/reload_user.cmo v2/reload_lib.cmo";
 program = "v2/reload_pair.cma";
 ocamlc.byte;
 flags = "";
 ocaml;
 check-ocaml-output;
*)

(* A #load of a unit makes its compile-time part current with its
   run-time part: after the #load of a second version of Reload_lib,
   under the same interface, a phrase reads the second version in both
   parts.  The compile-time part loaded is the one beside the object
   given, which the compilation of the unit wrote with it, rather than
   the first in the load path.  A phrase entered before the #load keeps
   the version that it was entered with, in both parts, as code keeps
   the units that it was linked with. *)

#directory "v1";;
#load "v1/reload_lib.cmo";;
let first = Reload_lib.x, $(Expr.int Reload_lib.n);;
let run_time_x () = Reload_lib.x;;
$let[..] compile_time_n () = Expr.int Reload_lib.n;;
#directory "v2";;
#load "v2/reload_lib.cmo";;
let second = Reload_lib.x, $(Expr.int Reload_lib.n);;
let earlier = first, run_time_x (), $(compile_time_n ());;
#load "v1/reload_lib.cmo";;
let third = Reload_lib.x, $(Expr.int Reload_lib.n);;

(* The compile-time parts of the units of an archive are made current
   each once, those that others require first, from beside the archive:
   Reload_user comes first in the archive, and its compile-time part
   requires that of Reload_lib. *)
#load "v2/reload_pair.cma";;
let fourth =
  Reload_lib.x, $(Expr.int Reload_lib.n), $(Expr.int Reload_user.tens);;
#load "v1/reload_pair.cma";;
let fifth =
  Reload_lib.x, $(Expr.int Reload_lib.n), $(Expr.int Reload_user.tens);;
