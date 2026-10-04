(* TEST
 flags = "-w -a";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* Compile-time code in the body of a functor or of a template may name
   a member that has no values of the parameter. *)

module type S = sig type t end

module G (X : sig module A : sig type t end val n : int end) = struct
  $let p = (module X.A : S)
  let r = $(ignore p; << 1 >>) + X.n
end

module T $(X : sig module A : sig type t end val n : int end) = struct
  $let p = (module X.A : S)
  let r = $(ignore p; << 1 >>) + X.n
end

module V = struct module A = struct type t = int end let n = 2 end
module H = G (V)
module I = T$(V)

let () = Printf.printf "%d %d\n" H.r I.r
