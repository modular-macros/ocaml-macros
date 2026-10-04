(* The splice is in [F], whose application in [T]'s body is instantiated
   by the application of [T] in a functor body, which is evaluated at the
   functor's definition: that application evaluated the splice. *)

module F $(X : sig $val n : int end) = struct
  let v = $(if X.n > 1 then failwith "too big" else Expr.int X.n)
end

module T $(X : sig $val n : int end) = struct
  module C = F$(X)
end

module G () = struct
  module B = T$(struct $let n = 2 end)
end
