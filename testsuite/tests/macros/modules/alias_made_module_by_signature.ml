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

(* A structure under two signatures, of which the first narrows a
   member that has no compile-time components and the second makes an
   alias of the module that holds the member a module of its own. *)

module M = ((struct
  module B = struct
    $let j = 1
    module C = struct let x = 1 let y = 2 end
  end
  module A = B
end : sig
  module B : sig $val j : int module C : sig val y : int end end
  module A = B
end) : sig
  module A : sig $val j : int module C : sig val y : int end end
end)

let result = M.A.C.y + $(Expr.int M.A.j)
let () = print_int result; print_newline ()
