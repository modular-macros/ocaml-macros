(* The body of the functor unpacks a first-class module: each
   application chooses a representation, in the unit that applies it. *)
module type S = sig type t val v : t val show : t -> string end
module F () = struct
  include (val if Sys.getenv_opt "CHOICE" <> None
               then (module struct type t = int let v = 1 let show = string_of_int end : S)
               else (module struct type t = string let v = "s" let show x = x end : S) : S)
end
$let[..] zero () = Expr.int 0
