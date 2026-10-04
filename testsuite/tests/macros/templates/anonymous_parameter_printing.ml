(* TEST
 expect;
*)

(* The type of a template with an anonymous parameter is printed with
   the parameter's module type in parentheses unless it is a path that
   can follow the dollar sign: a path through an application is
   parenthesized. *)

module G (X : sig end) = struct module type S = sig end end
module X = struct end
module H $(_ : G(X).S) = struct end
;;
[%%expect{|
module G : (X : sig end) -> sig module type S = sig end end
module X : sig end
module H : $(G(X).S) -> sig end
|}]

module type Plain = sig end
module K $(_ : Plain) = struct end
;;
[%%expect{|
module type Plain = sig end
module K : $Plain -> sig end
|}]
