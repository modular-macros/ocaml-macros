(* Required by nothing; its initialization hands the witness of Choice
   to Leak_via. *)
let () = Leak_via.cell := Choice.proof
