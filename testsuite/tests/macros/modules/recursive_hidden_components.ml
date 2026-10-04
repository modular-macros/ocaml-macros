(* TEST
 flags = "-w -a";
 {
   bytecode;
 }{
   native;
 }
*)

(* A module whose compile-time components a signature hides has no
   compile-time code for a recursive module that binds it or is defined
   by it. *)

module MF (X : sig val v : int end) = struct
  $let k = 40
  let v = X.v + $(Expr.int k)
end

module V = struct let v = 2 end

module C = struct
  $let k = 1
  let v = 2
end

module rec A : sig val f : unit -> int end = struct
  module M = (MF (V) : sig val v : int end)
  module N = (C : sig val v : int end)
  let f () = M.v + N.v + B.g ()
end
and B : sig val g : unit -> int end = struct
  let g () = 0
end

module rec D : sig val v : int end = (MF (V) : sig val v : int end)
and E : sig val g : unit -> int end = struct
  let g () = D.v
end

let () = Printf.printf "%d %d\n" (A.f ()) (E.g ())
