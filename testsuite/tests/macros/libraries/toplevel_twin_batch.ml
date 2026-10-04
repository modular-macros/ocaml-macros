(* Helper unit for toplevel_twin.ml: the batch compilation of the calls
   of the session, whose compile-time code counts on one counter. *)

let first = $(Expr.int (Counter.next ()))
let second = $(Expr.int (Twin_next.next ()))
let third = $(Expr.int (Twin_tens.tens ()))
let fourth = $(Expr.int (Counter.next ()))
let () = Printf.printf "%d %d %d %d\n" first second third fourth
