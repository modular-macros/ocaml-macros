(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* An effect handler of a [try] is translated as in plain OCaml in
   run-time code, in compile-time code, in a quotation, and around or
   under a splice. *)

type _ Effect.t += Ask : int -> int Effect.t
type _ Effect.t += $Ask_s : int -> int Effect.t

let handled f =
  try f () with effect Ask n, k -> Effect.Deep.continue k (n * 2)

$let s =
  try Effect.perform (Ask_s 5) + 1
  with effect Ask_s n, k -> Effect.Deep.continue k (n * 3)

let q = $(<< fun () ->
  try Effect.perform (Ask 4) + 100
  with effect Ask n, k -> Effect.Deep.continue k (n + 1) >>)

let r = try $(Expr.int s) + Effect.perform (Ask 1)
        with effect Ask n, k -> Effect.Deep.continue k (n - 1)

let t =
  try Effect.perform (Ask 3) with
  | Not_found -> 0
  | effect Ask n, k -> Effect.Deep.continue k $(<< n * 10 >>)

let () =
  Printf.printf "%d %d %d %d %d\n"
    (handled (fun () -> Effect.perform (Ask 7))) $(Expr.int s) (q ()) r t
