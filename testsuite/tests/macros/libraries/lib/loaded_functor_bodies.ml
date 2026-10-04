(* Templates whose bodies print the line that their argument gives,
   applied in the bodies of functors, between static bindings that
   print *)
module Say $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  let x = 1
end
module Say_static $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  $let s = 1
  let x = 1
end
$let () = print_endline "1 static binding"
module L2 = struct $let line = "2 result without compile-time components" end
module F2 (A : sig end) = struct module R = Say$(L2) end
module L3 = struct $let line = "3 result with compile-time components" end
module F3 (A : sig end) = struct module R = Say_static$(L3) end
$let () = print_endline "4 static binding"
module L5 = struct $let line = "5 curried functor" end
module F5 (A : sig end) (B : sig end) = struct module R = Say$(L5) end
module L6 = struct $let line = "6 nested functor" end
module F6 (A : sig end) = struct
  module N (B : sig end) = struct module R = Say$(L6) end
end
module L7 = struct $let line = "7 whole body" end
module F7 (A : sig end) = Say$(L7)
module L8 = struct $let line = "8 include" end
module F8 (A : sig end) = struct include Say$(L8) end
$let () = print_endline "9 static binding"
module R2 = F2 (struct end)
$let k = 40
