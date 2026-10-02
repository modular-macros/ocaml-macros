(* In the body of a functor the hole is filled at each application: the
   functor is marked, whatever the splice builds. *)
module F () = struct include (val $(<< (module Rep.Native : Rep.S) >>) : Rep.S) end
