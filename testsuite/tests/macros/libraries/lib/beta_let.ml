(* The code the splice builds binds a module path to a name, and packs
   the name: no choice. *)
include (val $(<< let module R = Rep.Native in (module R : Rep.S) >>)
           : Rep.S)
