(* TEST
 {
   ocamldoc with html;
 }{
   ocamldoc with latex;
 }{
   ocamldoc with man;
 }
*)

(** Static bindings and generators are documented with their keywords.
    A compile-time exception or extension constructor is documented with
    the dollar of its declaration, and a parameter of a template with the
    dollar before its parenthesis; the run-time and plain ones beside them
    have none. *)

val run : int
(** A value of run-time code *)

$val static : int
(** A static binding *)

$val[..] generator : int expr -> int expr
(** A generator *)

exception Run_failure of int
(** A run-time exception *)

exception $Static_failure of int
(** A compile-time exception *)

type t = ..

type t += Run_case | $Static_case of int
(** A run-time and a compile-time constructor *)

module type S = sig val k : int end

module Functor : functor (X : S) -> S
(** A functor *)

module Template : $(X : S) -> S
(** A template *)

module Mixed : functor (X : S) $(Y : S) -> S
(** A functor of a plain parameter and a template parameter *)

module Generative : $() -> S
(** A template of no parameter *)

module type Template_type = $(X : S) -> S
(** The type of a template *)
