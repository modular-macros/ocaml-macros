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

(* The names that a template's body binds -- a loop index, the
   parameter of a function with cases, a recursive module, an exception,
   extension constructors -- are the body's own in the code that the
   body's splices build. *)

module type S = sig val v : int end

module T $(X : S) = struct
  let () = for i = 0 to 2 do print_int $(<< i + X.v >>) done
  let f = function 0 -> $(<< X.v >>) | n -> n
  module rec R : sig val z : int end = struct let z = X.v + 1 end
  let r = $(<< R.z * 10 >>)
  exception E of int
  let e = try raise (E X.v) with E n -> $(<< n + 100 >>)
  let e2 = $(<< try raise (E 7) with E n -> n >>)
  type ext = ..
  type ext += K of int | L
  let k = match $(<< K 5 >>) with K n -> n | _ -> 0
  let l = $(<< L >>) = L
end

module A = T$(struct let v = 3 end)
module B = T$(struct let v = 4 end)

let () =
  Printf.printf "\n%d %d %d %d %d %d %d %b\n"
    (A.f 0) (A.f 9) A.R.z A.r A.e A.e2 A.k A.l;
  Printf.printf "%d %d %d\n" (B.f 0) B.r B.e
