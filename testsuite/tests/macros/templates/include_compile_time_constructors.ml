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

(* A template's result that extends a type with a compile-time
   constructor and a run-time one, included or opened: compile-time code
   after the include or the open matches the compile-time constructor,
   and run-time code the run-time one. *)

type e = ..

module T $(X : sig $val v : int  val w : int end) = struct
  type e += $K of int | L of int
  $let k = K (X.v * 2)
  let l = L X.w
end

module A = struct $let v = 3  let w = 5 end

module M = struct
  include T$(A)
  $let n = match k with K n -> n + 1 | _ -> 0
  let m = $(Expr.int n)
  let p = match l with L n -> n | _ -> 0
end

open T$(A)
$let n2 = match k with K n -> n + 2 | _ -> 0
let m2 = $(Expr.int n2)
let p2 = match l with L n -> n * 10 | _ -> 0

let () = Printf.printf "%d %d %d %d\n" M.m M.p m2 p2
