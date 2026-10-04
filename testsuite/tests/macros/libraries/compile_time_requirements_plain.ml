(* A unit without a top-level splice, whose static binding aliases a
   unit of a compile-time library *)
$let aliased = let module A = Static_alias in 1
let () = print_endline "linked without the compile-time library"
