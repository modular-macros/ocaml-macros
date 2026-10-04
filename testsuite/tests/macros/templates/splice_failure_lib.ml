(* A template of another unit: its splice is in this file.  The
   signature hides a member of its result, so that the template is
   coerced, its dynamic component with it. *)

module M : sig
  module F : $(X : sig $val n : int end) -> sig val v : int end
end = struct
  module F $(X : sig $val n : int end) = struct
    let hidden = 0
    let v = $(if X.n > 1 then failwith "too big" else Expr.int X.n)
  end
end
