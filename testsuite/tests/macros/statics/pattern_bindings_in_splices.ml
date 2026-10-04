(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* The variables that a static binding binds with a pattern are used in
   the top-level splices of their unit, whatever the pattern and what
   it is matched against: a tuple of expressions, a value, a
   constructor, a record, an alias, an or-pattern. *)

type r = { f : int; g : int }

$let (a, b) = (10, 20)
$let pair = (1, 2)
$let (c, d) = pair
$let ((e, f), g) = ((3, 4), 5)
$let (h, _) as both = (6, 7)
$let { f = i; g = j } = { f = 8; g = 9 }
$let (Some k, l) = (Some 11, 12) [@@warning "-8"]
$let [m; n] = [13; 14] [@@warning "-8"]
$let ((o, _) | (_, o)) = (15, 16)
$let (p, q) = (a + c, b + d)

let top =
  [ $(Expr.int a); $(Expr.int b); $(Expr.int c); $(Expr.int d);
    $(Expr.int e); $(Expr.int f); $(Expr.int g); $(Expr.int h);
    $(Expr.int (fst both + snd both)); $(Expr.int i); $(Expr.int j);
    $(Expr.int k); $(Expr.int l); $(Expr.int m); $(Expr.int n);
    $(Expr.int o);
    $(Expr.int p); $(Expr.int q) ]

(* In a submodule, where the splices follow in the same structure, and
   in the body of a template, at each instance. *)

module M = struct
  $let (x, y) = (21, 22)
  let v = $(Expr.int x) + $(Expr.int y)
  module N = struct
    $let (z, w) = (x + 2, y + 2)
    let v = $(Expr.int z) + $(Expr.int w) + $(Expr.int x)
  end
end

module T $(P : sig $val k : int end) = struct
  $let (s, t) = (P.k, P.k + 1)
  let v = $(Expr.int s) * $(Expr.int t)
end
module A = struct $let k = 6 end
module I = T$(A)

$let (after, last) = (31, 32)
let z = $(Expr.int after) + $(Expr.int last)

let () =
  List.iter (fun n -> print_int n; print_char ' ') top;
  print_newline ();
  Printf.printf "%d %d %d %d\n" M.v M.N.v I.v z
