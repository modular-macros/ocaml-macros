(* The unit applies, at the top level of its structure, a functor of
   its own that a submodule defines. *)
module type T = sig type t val v : t end
module Sub = struct
  module G () = struct
    include (val if Sys.getenv_opt "CHOICE" <> None
                 then (module struct type t = int let v = 1 end : T)
                 else (module struct type t = string let v = "s" end : T) : T)
  end
end
module A = Sub.G ()
let size = 1
