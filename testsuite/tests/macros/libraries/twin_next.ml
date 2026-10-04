(* Helper unit for toplevel_twin.ml: a static binding that calls a unit
   of a compile-time library. *)

$let next () = Counter.next ()
