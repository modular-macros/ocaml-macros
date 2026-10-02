(* The code the splice builds names a module of the unit itself. *)
module Here = struct type t = char let v = 'c' let show = String.make 1 end
include (val $(<< (module Here : Rep.S) >>) : Rep.S)
