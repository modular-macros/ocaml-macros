$let r = ref 0

module T $(X : sig end) = struct
  let a = $(r := !r + 1; << 0 >>)
end

module E = struct end
module I = T$(E)

$let y = !r
let z = $(Expr.int y)
