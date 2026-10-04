(* A template whose body has a static binding and a splice, each
   printing, applied at the top level and in the body of a functor *)
module T $(P : sig $val line : string end) = struct
  $let () = print_endline (P.line ^ ": static binding")
  let x = $(print_endline (P.line ^ ": splice"); << 1 >>)
end
module L1 = struct $let line = "at the top level" end
module A = T$(L1)
module L2 = struct $let line = "in the body of a functor" end
module F (X : sig end) = struct module R = T$(L2) end
module B = F (struct end)
let total = A.x + B.R.x
$let k = 40
