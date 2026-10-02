(* Types of Choice and no value of it: the unit requires nothing. *)
type t = Choice.t
type u = Choice.u
let cell : (t, u) Choice.eq option ref = ref None
