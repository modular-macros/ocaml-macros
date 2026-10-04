(* The unit of the test without its splice *)
module Alias = Required_units_alias
let () =
  Printf.printf "compare = %d\n"
    (Required_units_external.compare_strings "a" "a")
