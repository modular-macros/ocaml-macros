(* Given to -static-use by splice_concurrent.ml: the runner loads it
   before the static program, and its initialisation runs the
   compilation that SPLICE_PEER names, of the same unit in the same
   directory, to its end.  The peer is not given this file, and runs no
   peer of its own.  This file is not a test. *)

let () =
  match Sys.getenv_opt "SPLICE_PEER" with
  | Some command ->
      if Sys.command command <> 0 then failwith "the peer compilation failed"
  | None -> ()
