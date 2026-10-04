(* TEST *)

(* A method of a class in the body of a functor may splice the code of
   a generator of that body that names the functor's parameter: each
   application of the functor has a class of its own. *)

module F (X : sig val k : int end) = struct
  $let[..] gen () = << X.k >>
  class c = object method m = $(gen ()) end
end

module A = F (struct let k = 1 end)
module B = F (struct let k = 2 end)

module G (X : sig type t val v : t end) = struct
  $let[..] gen () = << X.v >>
  class c = object method m : X.t = $(gen ()) end
end

module C = G (struct type t = int let v = 1 end)
module D = G (struct type t = string let v = "two" end)

let () =
  Printf.printf "%d%d\n" (new A.c)#m (new B.c)#m;
  Printf.printf "%d%s\n" (new C.c)#m (new D.c)#m
