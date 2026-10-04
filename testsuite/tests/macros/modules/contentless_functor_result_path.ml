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
   of a functor application whose argument hides a static binding. *)

module F (A : sig module R : sig type t end end) = struct module R = A.R end
module X =
  F ((struct $let k = 1 module R = struct type t = int end end
      : sig module R : sig type t end end))
module type S = sig type t end

$let p = (module X.R : S)

let result = $(ignore p; << 1 >>)
let () = print_int result; print_newline ()
