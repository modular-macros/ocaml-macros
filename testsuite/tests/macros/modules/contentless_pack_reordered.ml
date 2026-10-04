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

(* Compile-time code may pack a module of the unit that has no values,
   at a signature that lists its submodules in another order. *)

module M = struct module A = struct end module B = struct end end
module type S = sig module B : sig end module A : sig end end

$let p = (module M : S)

let result = $(ignore p; << 1 >>)
let () = print_int result; print_newline ()
