(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 flags = "-I lib";
 all_modules = "lib/choice.ml lib/values_only.ml lib/via.ml lib/leak_via.ml lib/leak_mid.ml lib/gen_functor.ml lib/applies.ml";
 compile_only = "true";
 ocamlc.byte;
 all_modules = "lib/choice.cmo lib/values_only.cmo";
 program = "lib/gen.cma";
 compile_only = "false";
 flags = "-a";
 ocamlc.byte;
 all_modules = "lib/leak_via.cmo lib/leak_mid.cmo";
 program = "lib/leak.cma";
 ocamlc.byte;
 flags = "";
 ocaml;
 check-ocaml-output;
*)

(* From an archive given to #static_use, a unit that chooses the
   representation of a type when it is initialized, or that requires
   one, is passed over, and a phrase whose compile-time part requires
   it, directly or through another unit, is refused with the chain
   named; an object given is refused as a whole, as is one applying a
   functor whose body unpacks a first-class module.  A unit loaded for
   compile-time code refers to the copies loaded for it: one that
   #load alone has loaded is not found. *)

#static_dir "lib";;
#static_use "gen.cma";;
$let s = Values_only.name;;
$let n = match Choice.proof with Some Choice.Refl -> Choice.f Choice.v | None -> 0;;
#static_use "via.cmo";;
$let m = Via.n;;
#static_use "choice.cmo";;
#static_use "leak.cma";;
$let w = match !Leak_via.cell with Some Choice.Refl -> 1 | None -> 0;;
#load "gen_functor.cmo";;
#static_use "applies.cmo";;
#static_use "gen_functor.cmo";;
#static_use "applies.cmo";;
$let t = Applies.size;;
