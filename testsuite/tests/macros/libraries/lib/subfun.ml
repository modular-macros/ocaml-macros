(* A functor in a submodule whose body unpacks a first-class module;
   the unit does not apply it. *)
module type T = sig type t val v : t end
module Sub = struct
  module G () = struct
    include (val if Sys.getenv_opt "CHOICE" <> None
                 then (module struct type t = int let v = 1 end : T)
                 else (module struct type t = string let v = "s" end : T) : T)
  end
end
