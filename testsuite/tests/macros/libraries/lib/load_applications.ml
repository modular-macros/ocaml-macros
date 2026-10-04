(* Templates whose bodies have a static binding and whose results have
   no compile-time components, applied at the top level of the unit and
   in the body of a functor *)
module T $(P : sig end) = struct
  $let () = print_endline "application at the top level"
  let x = 1
end
module U $(P : sig end) = struct
  $let () = print_endline "application in the body of a functor"
  let x = 2
end
module E = struct end
module R = T$(E)
module G (A : sig end) = struct module R = U$(E) end
module H = G (E)
$let k = 40
