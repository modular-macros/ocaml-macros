(* TEST
 toplevel;
*)

(* The diagnostics of a template's body in the toplevel.  A warning of
   the translation of the body is reported once, by the phrase's
   compile-time part, with or without an application, and for a template
   defined in another template's body.  A splice of the body that raises
   is reported at the splice, in the phrase that defines the template,
   with the application that evaluated it, which fails. *)

module F $() = struct
  let f y = y + 1 [@@inline] [@@inline]
end;;
module A = F$();;
module B = F$();;

module T $() = struct
  module G $() = struct
    let g y = y + 2 [@@inline] [@@inline]
  end
  module C = G$()
end;;
module D = T$();;

module H $(X : sig $val n : int end) = struct
  let v = $(if X.n > 1 then failwith "too big" else Expr.int X.n)
end;;
module E = H$(struct $let n = 1 end);;
module K = H$(struct $let n = 2 end);;
let v = E.v;;
