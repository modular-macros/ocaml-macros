(* A template whose body applies another, both printing, applied at the
   top level and in the body of a functor, between static bindings that
   print *)
module Say $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  let x = 1
end
module Outer $(P : sig $val line : string end) = struct
  $let () = print_endline (P.line ^ ", before")
  module R = Say$(P)
  $let () = print_endline (P.line ^ ", after")
end
$let () = print_endline "1 static binding"
module L2 = struct $let line = "2 at the top level" end
module O2 = Outer$(L2)
module L3 = struct $let line = "3 in the body of a functor" end
module F3 (A : sig end) = struct module O = Outer$(L3) end
$let () = print_endline "4 static binding"
$let k = 40
