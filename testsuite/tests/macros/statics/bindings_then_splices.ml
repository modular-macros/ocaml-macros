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

(* When a unit is compiled its static bindings run first, in the order
   in which they are written, those of a module and of an instance of
   a template at the place of the module and of the application.  The
   splices run afterwards, in the order in which they are written,
   those of an instance at the place of the application. *)

$let p n = print_int n; print_char (Char.chr 32); Expr.int n

let a = $(p 5)

$let s = p 1

module M = struct
  let b = $(p 6)
  $let t = p 2
end

module T $(X : sig end) = struct
  $let u = p 3
  let c = $(p 8)
end

let d = $(p 7)

module I = T$(struct end)

$let w = p 4

let e = $(p 9)

let () = $(print_newline (); << () >>)
