(* A functor whose body unpacks a first-class module, applied to a
   module of the unit and to a submodule of one *)
module type S = sig type t end
let p = (module struct type t = int end : S)
module F (X : sig end) () = struct include (val p : S) end
module A = struct end
module Sub = struct module A = struct end end
module B = F (A) ()
module C = F (Sub.A) ()
