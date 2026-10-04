(* Helper unit for toplevel_twin.ml: a static binding that calls that of
   another unit, whose compile-time part this one's then requires. *)

$let tens () = 10 * Twin_next.next ()
