(* TEST
 ocamldoc with html;
*)

(** Static bindings and generators are documented with their keywords.
    A compile-time exception or extension constructor is documented with
    the dollar of its declaration, and a parameter of a template and the
    argument of an application of a template with the dollar before their
    parenthesis; the run-time and plain ones beside them have none. *)

(** A value of run-time code *)
let run = 1

(** A static binding *)
$let static = 2

(** A generator *)
$let[..] generator x = << $x + 1 >>

(** A run-time exception *)
exception Run_failure of int

(** A compile-time exception *)
exception $Static_failure of int

(** A compile-time rebinding *)
exception $Static_rebinding = Static_failure

type t = ..

(** A run-time and a compile-time constructor *)
type t += Run_case | $Static_case of int

module type S = sig val k : int end

module M = struct let k = 1 end

(** A functor *)
module Functor (X : S) = struct let k = X.k end

(** A template *)
module Template $(X : S) = struct let k = X.k end

(** A template of no parameter *)
module Generative $() = struct let k = 2 end

(** An application of a functor *)
module Functor_instance = Functor(M)

(** An application of a template *)
module Template_instance = Template$(M)

(** An application of a template of no parameter *)
module Generative_instance = Generative$()
