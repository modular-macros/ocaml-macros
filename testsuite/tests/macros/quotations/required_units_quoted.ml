(* The same code, built by a splice *)
let () =
  $(<< let module Alias = Required_units_alias in
       Printf.printf "compare = %d\n"
         (Required_units_external.compare_strings "a" "a") >>)
