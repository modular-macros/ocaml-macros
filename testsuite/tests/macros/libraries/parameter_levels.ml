(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 all_modules = "lib/level_lang.ml";
 compile_only = "true";
 ocamlc.byte;
 ocaml;
 check-ocaml-output;
*)

(* A unit available to compile-time code and to run-time code is two
   modules of one name, and the level of a use chooses between them.  A
   module bound at the level of a structure, the parameter of a template
   among them, is made at run time: under a signature that gives a
   module by its module type, the module is the run-time one, and
   compile-time code cannot use its values.  Nothing at that level asks
   for the compile-time one. *)

#static_dir "lib";;
#directory "lib";;
#static_use "level_lang.cmo";;
#load "level_lang.cmo";;

module type LANG = sig type config val step : config -> config option end;;

(* An alias names the unit, at both levels. *)
module Kept $(D : sig module L = Level_lang end) = struct
  $let f c = D.L.step c
end;;

(* A module given by its module type is the run-time one. *)
module Make $(D : sig module L : LANG end) = struct
  $let f c = D.L.step c
end;;
module A : sig module L : LANG end = struct module L = Level_lang end;;
$let f c = A.L.step c;;
module Copy = struct include Level_lang end;;
$let f = Copy.step;;

(* The unit does not match a signature of compile-time values. *)
module type LANG_S = sig
  type config
  $val step : config -> config option
end;;
module L1 : LANG_S = Level_lang;;

(* So a template that runs an operation of its parameter at compile time
   is given it as a compile-time value, restated in each argument. *)
module Restated $(D : LANG_S with type config = int) = struct
  $let rec length c = match D.step c with None -> 0 | Some c -> 1 + length c
  let n = $(Expr.int (length 3))
end;;
module I = Restated$(struct
  type config = Level_lang.config
  $let step = Level_lang.step
end);;
I.n;;

(* Compile-time code may also take the module as a package. *)
$let pack = (module Level_lang : LANG with type config = int);;
$let length (module L : LANG with type config = int) c =
  let rec go c = match L.step c with None -> 0 | Some c -> 1 + go c in
  go c;;
let m = $(Expr.int (length pack 4));;
