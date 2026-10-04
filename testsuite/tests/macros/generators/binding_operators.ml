(* TEST
 readonly_files = "binding_operators_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "binding_operators_lib.ml binding_operators.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "binding_operators_lib.ml binding_operators.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A generator of another unit that uses a generator of its unit as a
   binding operator, [let*] or [and*], builds code that reaches the
   values of its unit, as when the operator is applied explicitly: the
   environment of the generator holds the environment of the operator.
   So does a generator that uses an operator of another module of its
   unit, that uses an operator in a splice or in the argument of a
   call, that calls such a generator, or that is recursive, a template
   whose splices and generators use an operator of its unit or of its
   own body, and a functor whose generator uses an operator of its
   body. *)

module L = Binding_operators_lib

let () =
  Printf.printf "%d %d %d\n" $(L.explicit ()) $(L.implicit ()) $(L.paired ())

let () = Printf.printf "%d %d\n" $(L.opened ()) $(L.qualified ())

let () =
  Printf.printf "%d %d %d %d\n"
    $(L.nested ()) $(L.in_splice ()) $(L.calling ()) $(L.count 2)

module V = struct let v = 5 end
module M = L.F$(V)

let () =
  Printf.printf "%d %d %d %d\n"
    M.unit_operator M.body_operator
    $(M.unit_generator ()) $(M.body_generator ())

module N = L.G (V)

let () = Printf.printf "%d\n" $(N.generator ())
