(* TEST
 readonly_files = "su_choice.ml su_via.ml su_via2.ml su_intf.mli";
 readonly_files += " load_corrupt.truncated";
 setup-ocamlc.byte-build-env;
 all_modules = "su_choice.ml su_via.ml su_via2.ml su_intf.mli";
 compile_only = "true";
 ocamlc.byte;
 script = "cp load_corrupt.truncated su_truncated.cmo";
 script;
 flags = "-I . -I-static .";
 ocaml;
 check-ocaml-output;
*)

(* A file given to #static_use that is not an object, or is a truncated
   one, is reported.  A unit that requires a unit refused earlier is
   refused for it, through the units between them. *)

#static_use "su_intf.cmi";;
#static_use "su_truncated.cmo";;
#static_use "su_choice.cmo";;
#static_use "su_via.cmo";;
#static_use "su_via2.cmo";;

(* Compile-time code that uses a unit whose implementation cannot be
   found is told to load it. *)
$let y = Su_intf.x;;
let a = 1;;
