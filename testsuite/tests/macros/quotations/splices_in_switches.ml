(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* A splice outside a quotation takes the place of its code wherever it
   stands: in a case of a match on constructors or on strings, in the
   default case, in the scrutinee of a match with an exception case, in
   the bound of a loop and in the argument of a method call.  Matches,
   loops and classes without a splice beside them are unchanged. *)

type t = A of int | B of int | C of int | D | E | F

let classify c = match c with D -> $(<< 3 >>) | E -> 4 | A _ -> 5 | _ -> 6
let classify2 c =
  match c with A x -> $(<< x + 30 >>) | B _ -> 4 | C _ -> 5 | D -> 1 | _ -> 0
let classify3 c =
  match c with A x -> x | B y -> y | C _ -> $(<< 7 >>) | D -> 1 | E | F -> 2

let str v = match v with "a" -> $(<< 3 >>) | "b" -> 4 | _ -> 5
let str2 v = match v with "a" -> 3 | "bb" -> 4 | _ -> $(<< 50 >>)
let str_plain v = match v with "x" -> 1 | _ -> 2

let assoc l =
  match List.assoc $(<< 1 >>) l with x -> x + 1 | exception Not_found -> 0
let pair l =
  match (List.length l, $(<< 2 >>)) with (a, b) -> a * b | exception Exit -> 0
let either p = match p with (1, y) | (2, y) -> $(<< 100 >>) + y | _ -> 0
let either2 p = match p with (1, y) | (y, 2) -> $(<< y * 2 >>) | _ -> 0

let loop = let r = ref 0 in for i = 0 to 3 do r := !r + i done; !r
let loop2 = let r = ref 0 in for i = 0 to $(<< 4 >>) do r := !r + i done; !r

let send (o : < m : int -> int >) = o#m $(<< 2 >>)
class c (x : int) = object method m y = x + y end

let () =
  Printf.printf "%d %d %d %d\n"
    (classify D) (classify E) (classify (A 1)) (classify F);
  Printf.printf "%d %d %d %d %d\n"
    (classify2 (A 1)) (classify2 (B 1)) (classify2 (C 1)) (classify2 D)
    (classify2 F);
  Printf.printf "%d %d %d %d\n"
    (classify3 (A 8)) (classify3 (C 1)) (classify3 D) (classify3 E);
  Printf.printf "%d %d %d %d %d %d %d\n"
    (str "a") (str "b") (str "c") (str2 "a") (str2 "bb") (str2 "z")
    (str_plain "x");
  Printf.printf "%d %d %d\n" (assoc [1, 10]) (assoc []) (pair [1; 2; 3]);
  Printf.printf "%d %d %d %d %d\n"
    (either (1, 5)) (either (2, 6)) (either (3, 3)) (either2 (1, 4))
    (either2 (7, 2));
  Printf.printf "%d %d %d %d\n" loop loop2 (send (new c 10)) ((new c 1)#m 1)
