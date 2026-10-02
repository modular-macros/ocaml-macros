(* Harmless functors, of the unit and of another unit, in a structure
   under a signature and applied *)
module H () = (struct type t = int let v = 3 let show = string_of_int end
               : Gh_lib.S)
module A =
  (struct module H = H module H' = Gh_lib.H end
   : sig
       module H : functor () -> Gh_lib.S
       module H' : functor () -> Gh_lib.S
     end)
module M = A.H ()
module M' = A.H' ()
let shown = M.show M.v ^ M'.show M'.v
