(* The primitive is implemented by the C stubs of unix, of which no
   unit is required. *)
external gettimeofday : unit -> float = "caml_unix_gettimeofday"
let positive () = gettimeofday () > 0.0
