(* Static bindings that print, at the top level, in a structure and in
   the body of a functor, interleaved with applications of a template
   whose body prints the line that its argument gives *)
module Say $(P : sig $val line : string end) = struct
  $let () = print_endline P.line
  let x = 1
end
$let () = print_endline "1 static binding"
module L2 = struct $let line = "2 application at the top level" end
module A2 = Say$(L2)
$let () = print_endline "3 static binding"
module M = struct
  $let () = print_endline "4 static binding in a structure"
  module L5 = struct $let line = "5 application in a structure" end
  module A5 = Say$(L5)
  $let () = print_endline "6 static binding in a structure"
end
module F (A : sig end) = struct
  $let () = print_endline "7 static binding in the body of a functor"
  module L8 = struct
    $let line = "8 application in the body of a functor"
  end
  module A8 = Say$(L8)
  $let () = print_endline "9 static binding in the body of a functor"
end
$let () = print_endline "10 static binding"
$let k = 40
