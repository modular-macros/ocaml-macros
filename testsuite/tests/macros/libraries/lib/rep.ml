(* The signature of a representation, and two of them: a client
   chooses one at compile time, which every instance then shares. *)
module type S = sig type t val v : t val show : t -> string end
module Native = struct type t = int let v = 1 let show = string_of_int end
module Emulated = struct type t = string let v = "s" let show x = x end
(* A representation chosen when the unit is initialized, as a value *)
let chosen : (module S) =
  if Sys.getenv_opt "CHOICE" <> None then (module Native) else (module Emulated)
