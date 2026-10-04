(* The same code, in the body of a template that the unit applies *)
module F$(X : sig end) = struct
  module Alias = Required_units_alias
  let () =
    Printf.printf "compare = %d\n"
      (Required_units_external.compare_strings "a" "a")
end
module V = struct end
module N = F$(V)
