(* TEST
 flags = "-w -a";
 {
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   compile_only = "true";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The splices of a quotation run in the order in which they are
   written, also where the translation orders the code otherwise (the
   fields of a record, labelled arguments, a tuple bound by a tuple
   pattern, the bindings of a recursive definition), and also when
   they quote binders of the quotation. *)

$let p n = print_int n; print_char (Char.chr 32); Expr.int n
$let pc n (c : int expr) = print_int n; print_char (Char.chr 32); c

type r = { u : int; v : int }

$let q1 = << { v = $(p 1); u = $(p 2) } >>

$let q2 = << let f ~a ~b = a - b in f ~b:$(p 3) ~a:$(p 4) >>

$let q3 = << let (a, b) = ($(p 5), $(p 6)) in a + b >>

$let q4 =
  << let rec x = $(p 7) :: (if true then [] else y)
     and k = fun n -> n + $(p 8)
     and y = [ $(p 9) ] in
     k (List.length x) >>

$let q5 = << fun x y -> { v = $(pc 10 << x >>); u = $(pc 11 << y >>) } >>

$let q6 =
  << fun z ->
       let (a, b) = ($(pc 12 << z >>), $(pc 13 << z + 1 >>)) in
       let f ~a ~b = a - b in
       f ~b:$(pc 14 << a >>) ~a:$(pc 15 << b >>) >>

let i = $(<< { v = $(p 16); u = $(p 17) } >>)

let () = $(print_newline (); << () >>)
