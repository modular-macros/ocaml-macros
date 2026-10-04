(* The code the splice builds is a structure whose module component is a
   module path: no choice. *)
include (val $(<< (module struct
                     type t = int
                     let v = 3
                     let show = string_of_int
                     module N = Rep.Native
                   end : Rep_mod.S2) >>)
           : Rep_mod.S2)
