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

(* The static bindings of the body of a template run at the place of
   each application, among the static bindings of the unit, and its
   splices at the place of each application, among the splices of the
   unit: two applications with a splice between them.  An application
   in the body of a functor counts once, where the functor is defined,
   its place being that of the application in the functor's body; the
   applications of the functor run nothing at compile time. *)

$let p n = print_int n; print_char (Char.chr 32); Expr.int n

module V = struct end

let before = $(p 8)

module T $(X : sig end) = struct
  $let u = p 0
  let c = $(p 9)
end

$let s1 = p 1

module F (Y : sig end) = struct
  $let inf = p 2
  module C = T$(V)
  let inbody = $(p 10)
end

$let s2 = p 3

module G = F (V)
module H = F (V)

let between = $(p 11)

module A = T$(V)

let mid = $(p 12)

module B = T$(V)

$let s3 = p 4

let last = $(p 13)

let () = $(print_newline (); << () >>)
