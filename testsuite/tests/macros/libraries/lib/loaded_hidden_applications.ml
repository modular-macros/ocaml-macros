(* Templates whose bodies print the line that their argument gives,
   applied under signatures that hide everything, between static
   bindings that print *)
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
module H2 = (Say$(L2) : sig end)
module L3 = struct $let line = "3 result with compile-time components" end
module H3 = (Say_static$(L3) : sig end)
$let () = print_endline "4 static binding"
module L5 = struct $let line = "5 in the body of a functor, without" end
module F5 (A : sig end) = struct module R = (Say$(L5) : sig end) end
module L6 = struct $let line = "6 in the body of a functor, with" end
module F6 (A : sig end) = struct module R = (Say_static$(L6) : sig end) end
module L7 = struct $let line = "7 whole body of a functor" end
module F7 (A : sig end) = (Say_static$(L7) : sig end)
module L8 = struct $let line = "8 in a hidden structure" end
module M8 = (struct module R = Say_static$(L8) end : sig end)
$let () = print_endline "9 static binding"
$let k = 40
