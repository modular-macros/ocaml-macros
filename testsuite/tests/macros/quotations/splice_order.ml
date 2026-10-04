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

(* The top-level splices of a unit run in the order in which they are
   written, also where the translation orders the code otherwise: the
   fields of a record, labelled arguments, and the bindings of a
   recursive definition. *)

$let p n = print_int n; print_char (Char.chr 32); Expr.int n

let a = $(p 1) + $(p 2)

type r = { u : int; v : int }
let e = { v = $(p 3); u = $(p 4) }

let f ~a ~b = a - b
let c = f ~b:$(p 5) ~a:$(p 6)

let rec x = $(p 7) :: (if true then [] else y)
and k = fun n -> n + $(p 8)
and y = [ $(p 9) ]

let g = function 0 when $(p 10) > 0 -> $(p 11) | _ -> $(p 12)

module M : sig val s2 : int val s1 : int end = struct
  let s1 = $(p 13)
  let s2 = $(p 14)
end

let h x = ($(p 15), fun y -> x + y + $(p 16))

let () = $(print_newline (); << () >>)
