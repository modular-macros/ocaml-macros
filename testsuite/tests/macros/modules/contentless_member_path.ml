(* TEST
 flags = "-w -a";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* Compile-time code may name a module that has no values through a
   module that has compile-time components. *)

module M = struct
  module A = struct $let k = 1 end
  module B = struct module C = struct type t = int end end
end
module type S = sig type t end

$let p = (module M.B.C : S)

let result = $(ignore p; << 1 >>)
let () = print_int result; print_newline ()
