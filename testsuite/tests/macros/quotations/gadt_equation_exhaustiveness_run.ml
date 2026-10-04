(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Quoted code whose match is exhaustive only by an equation runs right
   where the equation holds: spliced inside the match case.  Quoted code
   whose match is exhaustive without the equation carries no evidence of
   it and may leave the case; so may a match that is not exhaustive, which
   raises Match_failure on a value it does not match.  Each line is what
   the same program prints without quotations. *)

type (_, _) eql = Refl : ('a, 'a) eql
type _ t = A : int ref -> 'x t | B : int -> string t
type _ u = C : int ref -> 'x u | D : int -> string u | E : int -> string u
type _ e = Int : int e
type _ v = F : int ref -> 'x v | G : 'x e * int -> 'x v
type _ p = P : int ref -> 'x p | Q : int -> string p | R : int -> 'x p

$let[..] by_match : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  << fun (v : a t) -> match $r with
     | Refl -> $(<< fun (v : a t) -> match v with A n -> !n >>) v >>

$let[..] by_let : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  << fun (v : a t) -> match $r with
     | Refl -> $(<< fun (v : a t) -> let A n = v in !n >>) v >>

$let[..] by_parameter : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  << fun (v : a t) -> match $r with
     | Refl -> $(<< fun (A n : a t) -> !n >>) v >>

$let[..] by_function : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  << fun (v : a t) -> match $r with
     | Refl -> $(<< (function A n -> !n : a t -> int) >>) v >>

$let[..] by_tuple : type a. (a, int) eql expr -> (a t -> int) expr =
  fun r ->
  << fun (v : a t) -> match $r with
     | Refl -> $(<< fun (v : a t) -> match (v, 0) with (A n, _) -> !n >>) v >>

$let[..] two_missing : type a. (a, int) eql expr -> (a u -> int) expr =
  fun r ->
  << fun (v : a u) -> match $r with
     | Refl -> $(<< fun (v : a u) -> match v with C n -> !n >>) v >>

$let[..] by_argument : type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  << fun (v : a v) -> match $r with
     | Refl -> $(<< fun (v : a v) -> match v with F n -> !n >>) v >>

$let[..] refuted : type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  << fun (v : a v) -> match $r with
     | Refl ->
         $(<< fun (v : a v) -> match v with F n -> !n | G (_, _) -> . >>) v >>

$let[..] refuted_beside_variant :
    type a. (a, string) eql expr -> (a v -> int) expr =
  fun r ->
  << fun (v : a v) -> match $r with
     | Refl -> $(<< fun (v : a v) -> match (v, `X) with
                   | (F n, `X) -> !n
                   | (G (_, _), _) -> . >>) v >>

let by_match_run : int t -> int =
  $(by_match << Refl >>)
let by_let_run : int t -> int =
  $(by_let << Refl >>)
let by_parameter_run : int t -> int =
  $(by_parameter << Refl >>)
let by_function_run : int t -> int =
  $(by_function << Refl >>)
let by_tuple_run : int t -> int =
  $(by_tuple << Refl >>)
let two_missing_run : int u -> int =
  $(two_missing << Refl >>)
let by_argument_run : string v -> int =
  $(by_argument << Refl >>)
let refuted_run : string v -> int =
  $(refuted << Refl >>)
let refuted_beside_variant_run : string v -> int =
  $(refuted_beside_variant << Refl >>)

let () =
  List.iter (fun n -> print_int n; print_newline ())
    [ by_match_run (A (ref 1));
      by_let_run (A (ref 2));
      by_parameter_run (A (ref 3));
      by_function_run (A (ref 4));
      by_tuple_run (A (ref 5));
      two_missing_run (C (ref 6));
      by_argument_run (F (ref 7));
      refuted_run (F (ref 8));
      refuted_beside_variant_run (F (ref 9)) ]

(* Code that leaves the case. *)
$let[..] stash :
    type a. (a, int) eql expr -> (a p -> int) expr -> (a p -> int) expr =
  fun r c ->
  let cell = ref None in
  let _ : unit expr =
    << match $r with Refl -> $(cell := Some c; << () >>) >> in
  Option.get !cell

let total : string p -> int =
  $(stash (<< assert false >> : (string, int) eql expr)
     << fun v -> match v with P n -> !n | _ -> 10 >>)
[@@@warning "-partial-match"]
let partial : string p -> int =
  $(stash (<< assert false >> : (string, int) eql expr)
     << fun v -> match v with P n -> !n >>)

let () =
  print_int (total (Q 0)); print_newline ();
  print_endline
    (match partial (R 0) with
     | _ -> "matched"
     | exception Match_failure _ -> "Match_failure")
