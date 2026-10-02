(* A generative functor whose body only seals a type *)
module type S = sig type t val v : t val show : t -> string end
module H () = (struct type t = int let v = 1 let show = string_of_int end : S)
