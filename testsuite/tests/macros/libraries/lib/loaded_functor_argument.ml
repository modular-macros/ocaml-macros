(* Templates whose bodies print the line that their argument gives,
   applied in the structures given to a functor without compile-time
   components, between static bindings that print *)
module Say $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  let x = 1
end
module Say_static $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  $let s = 1
  let x = 1
end
module F (A : sig module R : sig val x : int end end) = struct
  let y = A.R.x + 1
end
$let () = print_endline "1 static binding"
module L2 = struct $let line = "2 result without compile-time components" end
module X2 = F (struct module R = Say$(L2) end)
module L3 = struct $let line = "3 result with compile-time components" end
module X3 = F (struct module R = Say_static$(L3) end)
$let () = print_endline "4 static binding"
module L5 = struct $let line = "5 in the body of a functor" end
module G (B : sig end) = struct
  module X5 = F (struct module R = Say$(L5) end)
end
$let () = print_endline "6 static binding"
$let k = 40
