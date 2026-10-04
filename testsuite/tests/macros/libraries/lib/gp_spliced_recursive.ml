(* A splice whose code denotes one module, in a unit that also binds
   recursive modules *)
module rec R : sig val n : int end = struct let n = 1 end
include (val $(<< (module Rep.Native : Rep.S) >>) : Rep.S)
