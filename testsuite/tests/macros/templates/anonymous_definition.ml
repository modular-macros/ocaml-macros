(* TEST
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

(* [module _ $(X : S) = ...]: an anonymous template is never applied,
   so its body never runs, and it occupies no position in the enclosing
   block. *)

let before = 1

module _ $(X : sig val v : int end) = struct
  let () = print_endline "never"
  let q = X.v
end

let after = 2

module _ $(X : sig $val s : int end) = struct $let t = X.s end

module F $(X : sig val v : int end) = struct let w = X.v + after end
module B = F$(struct let v = 10 end)

let () = Printf.printf "%d %d %d\n" before after B.w
