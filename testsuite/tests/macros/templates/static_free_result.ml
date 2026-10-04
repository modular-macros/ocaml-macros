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

(* Returning the parameter forwards its static payload. For a parameter
   with only ordinary fields that payload is unit. *)
module type Pure = sig val b : int val a : int end
module Id $(P : Pure) = P
module View = (Id : $(P : Pure) -> sig val a : int end)
module A = struct let b = 17 let a = 42 end
module R = View$(A)

(* A mixed result still needs the field permutation in both stages. *)
module type Mixed = sig $val k : int val a : int end
module Mixed_id $(P : Mixed) = P
module Mixed_view = (Mixed_id : $(P : Mixed) -> sig val a : int $val k : int end)
module B = struct $let k = 13 let a = 29 end
module S = Mixed_view$(B)

let () = Printf.printf "%d\n%d %d\n" R.a S.a $(Expr.int S.k)
