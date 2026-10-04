(* A unit of a compile-time library, with a type and an operation on it *)
type config = int
let step (c : config) : config option = if c > 0 then Some (c - 1) else None
