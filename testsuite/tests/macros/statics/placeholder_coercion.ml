(* TEST
 readonly_files = "placeholder_coercion_other.ml placeholder_coercion_lib.mli \
   placeholder_coercion_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "placeholder_coercion_other.ml placeholder_coercion_lib.mli \
     placeholder_coercion_lib.ml placeholder_coercion.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "placeholder_coercion_other.ml placeholder_coercion_lib.mli \
     placeholder_coercion_lib.ml placeholder_coercion.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A submodule with no compile-time part is a placeholder in the
   compile-time block of the module around it.  The interface of the
   library narrows such submodules, directly, two levels down, and
   through aliases, so the compile-time blocks are coerced when the
   compile-time part of the library is loaded here: the coercion of a
   placeholder is dropped, as compile-time code reads nothing of it.  An
   alias of a module with a compile-time part is coerced as that
   module.  An alias of another unit, narrowed by the interface, is a
   placeholder too: the compile-time part of the library no longer
   refers to that unit, which is not loaded for it. *)

module L = Placeholder_coercion_lib

$let s = L.M.g + L.N.Inner.h + L.A.k + L.Al.Whole.k + L.Al.j

let () =
  Printf.printf "%d %d %d %d %d %d\n" $(Expr.int s)
    L.M.D.y L.N.Inner.D.y (L.Al.Mark.get ()) (L.Al.Whole.Mark.get ())
    L.Across.x
