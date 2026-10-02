(* A datatype in the signature of the unpack is defined by every
   implementation with the same constructors. *)
module type D = sig type t = A | B val v : t end
include (val if Sys.getenv_opt "CHOICE" <> None
             then (module struct type t = A | B let v = A end : D)
             else (module struct type t = A | B let v = B end : D) : D)
