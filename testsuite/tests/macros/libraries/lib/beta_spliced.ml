(* The splice chooses the representation when the unit is compiled; the
   code it builds names one module, which every instance unpacks. *)
include (val $(if Sys.int_size >= 31 then << (module Rep.Native : Rep.S) >>
               else << (module Rep.Emulated : Rep.S) >>) : Rep.S)
