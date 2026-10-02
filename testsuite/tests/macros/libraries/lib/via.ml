(* A unit that uses a generative unit: its values may carry facts about
   that unit's instance. *)
let n = match Choice.proof with Some Choice.Refl -> Choice.f Choice.v | None -> 0
