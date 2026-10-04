(* TEST
 readonly_files = "splices_coerced_module.mli";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "splices_coerced_module.mli splices_coerced_module.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "splices_coerced_module.mli splices_coerced_module.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The code that a splice builds may mention the components of a module
   of its unit that the interface narrows: those the interface keeps
   and those it hides. *)

module M = struct let z = 2 let x = 1 end
let y = $(<< M.x * 10 + M.z >>)
let () = Printf.printf "%d %d\n" y M.x
