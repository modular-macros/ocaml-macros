(* The representation of t and of u, and whether they are equal, are
   chosen when the unit is initialized, by a first-class module
   unpacked at the top level of its structure: the instances of the
   unit that compile-time code and the program run may differ. *)
type (_, _) eq = Refl : ('a, 'a) eq
module type S = sig
  type t
  type u
  val v : t
  val f : u -> int
  val proof : (t, u) eq option
end
include (val if Sys.getenv_opt "CHOICE" <> None
             then (module struct
                     type t = string type u = string
                     let v = "s" let f = String.length let proof = Some Refl
                   end : S)
             else (module struct
                     type t = int type u = string
                     let v = 1 let f = String.length let proof = None
                   end : S) : S)
