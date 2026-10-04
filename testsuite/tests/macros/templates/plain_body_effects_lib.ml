(* The compilation of this unit and that of a unit that uses it each have
   their own counter.  Here the static binding of [Mixed] runs first,
   then the splices of the three applications in the body of [G], in
   declaration order, and the integer that the splice of [Mixed]
   generates is the static value [M.serial]. *)
$let count = ref 0
$let next () = incr count; !count

module Pure $(X : sig end) = struct let serial = $(Expr.int (next ())) end
module Mixed $(X : sig val x : int end) = struct
  $let serial = next ()
  let captured = $(Expr.int serial)
  let value = X.x
end
module G (X : sig val x : int end) = struct
  module First = Pure$(X)
  module M = Mixed$(X)
  include Pure$(X)
end
module A = G(struct let x = 10 end)
module B = G(struct let x = 20 end)

let shared = $(Expr.int A.M.serial)
let total = $(Expr.int !count)
