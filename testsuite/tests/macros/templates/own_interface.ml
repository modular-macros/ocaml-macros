(* TEST
 readonly_files = "own_interface_lib.mli own_interface_lib.ml \
                   own_interface_plain.mli own_interface_plain.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "own_interface_lib.mli own_interface_lib.ml \
                  own_interface_plain.mli own_interface_plain.ml \
                  own_interface.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "own_interface_lib.mli own_interface_lib.ml \
                  own_interface_plain.mli own_interface_plain.ml \
                  own_interface.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The interface of a unit coerces the unit as a signature coerces a
   module, at run time and at compile time: it may drop and reorder
   values and static bindings, narrow a module with compile-time
   components and one without, narrow the parameter of a functor whose
   body has a hidden static binding, give a wider parameter to a
   template and to a template that a functor returns, and narrow the
   result of a template application.  An interface that shows no
   compile-time component leaves the splices of the unit, and its
   run-time components, as they are. *)

module A = struct let d = 17 let k = 42 let u = 0 let v = 5 end
module L = Own_interface_lib
module FA = L.F (A)
module GA = L.G (struct end)
module X = GA$(A)
module TA = L.T$(A)
let () =
  Printf.printf "%d %d %d %d %d %d\n"
    L.kept $(Expr.int L.s) L.spliced L.Mixed.b $(Expr.int L.Mixed.m)
    L.Plain.q;
  Printf.printf "%d %d %d %d %d %d\n"
    FA.L.K.k X.r X.w TA.w $(Expr.int TA.t) L.R.u

module P = Own_interface_plain
module FP = P.F (A)
let () =
  Printf.printf "%d %d %d %d %d\n" P.kept P.spliced P.Plain.q P.R.u FP.L.K.k
