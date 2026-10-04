(* TEST
 flags = "-w -a";
 readonly_files = "contentless_module_of_another_unit_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "contentless_module_of_another_unit_lib.ml \
     contentless_module_of_another_unit.ml";
   ocamlc.byte;
   check-ocamlc.byte-output;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "contentless_module_of_another_unit_lib.ml \
     contentless_module_of_another_unit.ml";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   run;
   check-program-output;
 }
*)

(* Compile-time code may name a module of another unit that has no
   values, as it may name one of its own unit: nothing of the other
   unit is read at compile time, and the unit need not be given for
   compile-time code.  The other unit is initialised when the program
   runs, and not when it is compiled. *)

module L = Contentless_module_of_another_unit_lib
module type S = sig type t end

$let p = (module L.M : S)

let r = $(ignore p; << 1 >>) + L.v
let () = print_int r; print_newline ()
