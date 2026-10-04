(* TEST
 toplevel;
*)

(* The static bindings of an opened structure are evaluated in the
   toplevel as in a unit, whether or not they bind a name. *)

open struct $let () = print_endline "a static binding of no name" end;;
open struct $let _ = print_endline "a static binding of a wildcard" end;;
open struct
  module N = struct
    $let () = print_endline "a static binding of a submodule"
  end
end;;
open struct $let x = (print_endline "a static binding of a name"; 5) end;;
let y = $(Expr.int x);;
