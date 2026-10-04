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

(* Compile-time code may name a member that has no values of the result
   of a template application that has no compile-time components. *)

module T $(P : sig end) = struct module A = struct type t = int end end
module E = struct end
module R = T$(E)
module type S = sig type t end

$let p = (module R.A : S)

let result = $(ignore p; << 1 >>)
let () = print_int result; print_newline ()
