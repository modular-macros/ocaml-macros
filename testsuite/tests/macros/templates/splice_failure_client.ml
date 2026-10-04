(* The application that evaluated the splice of the other unit. *)

module A = Splice_failure_lib.M.F$(struct $let n = 1 end)
module B = Splice_failure_lib.M.F$(struct $let n = 2 end)
