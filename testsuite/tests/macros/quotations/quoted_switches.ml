(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* A quoted match on a variant is code that matches: with several
   constructors with arguments, with cases left to a wildcard, and with
   spliced code in the cases.  A quoted method call passes its
   arguments. *)

type t = A of int | B of int | C | D of string
type u = P of int | Q of int | R of int | S of int | E | F | G

let f =
  $(<< fun v ->
       match v with A x -> x | B y -> y + 1 | C -> 0 | D s -> String.length s
    >>)

let g = $(<< fun v -> match v with P x -> x | Q y -> y + 1 | _ -> 100 >>)

$let[..] cases c =
  << fun v -> match v with P x -> x + $c | Q _ -> $c | E -> 2 * $c | _ -> 0 >>

let base = 1000
let h = $(cases << base >>)

let call = $(<< fun (o : < m : int -> int -> int >) -> o#m 1 2 >>)
let o = object method m a b = a * 10 + b end

let () =
  Printf.printf "%d %d %d %d\n" (f (A 1)) (f (B 2)) (f C) (f (D "abc"));
  Printf.printf "%d %d %d %d %d\n"
    (g (P 1)) (g (Q 2)) (g (R 3)) (g (S 4)) (g G);
  Printf.printf "%d %d %d %d\n" (h (P 1)) (h (Q 2)) (h E) (h F);
  Printf.printf "%d\n" (call o)
