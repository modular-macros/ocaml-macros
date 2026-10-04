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

(* The splices of a template's body run, when the body is instantiated,
   in the order in which they are written, also where the translation
   orders the code otherwise: the fields of a record, a tuple bound by
   a tuple pattern, the bindings of a recursive definition, and
   labelled arguments. *)

$let p n = print_int n; print_char (Char.chr 32); Expr.int n
$let pc n (c : int expr) = print_int n; print_char (Char.chr 32); c

type r = { u : int; v : int }
module F = struct let f ~a ~b = a - b end

module T $(X : sig end) = struct
  let e = { v = $(p 1); u = $(p 2) }
  let (a, b) = ($(p 3), $(p 4))
  let rec x = $(p 5) :: (if true then [] else y)
  and k = fun n -> n + $(p 6)
  and y = [ $(p 7) ]
  let g x y = F.f ~b:$(pc 8 << x >>) ~a:$(pc 9 << y >>)
end

module I = T$(struct end)
module J = T$(struct end)

let () = $(print_newline (); << () >>)
