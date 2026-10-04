(* A unit whose interface drops and reorders components of every kind:
   the helper of own_interface.ml *)
$let hidden = 5
let dropped = 17
let kept = 42
$let s = hidden + 1
module Plain = struct let p = 1 let q = 2 end
module Mixed = struct let a = 3 $let m = 7 let b = 4 end
module Empty = struct end
module F (P : sig val k : int val d : int end) = struct
  module L = struct $let e = 1 module K = P end
end
module G (P : sig end) =
  functor $(Q : sig val k : int end) -> struct
    let r = Q.k
    let w = Plain.q
  end
module T $(X : sig val v : int end) = struct let w = X.v * 10 $let t = 2 end
module J $(P : sig end) = struct let u = 1 let b = 2 end
module R = J$(Empty)
let spliced = $(Expr.int s)
