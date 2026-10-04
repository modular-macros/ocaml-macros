(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* A recursive group whose modules have no compile-time code, or only
   quotations, is compiled and evaluated as without compile-time code,
   at the top level of a unit, in the body of a functor and in the body
   of a template; a splice after the group may quote its modules. *)

module rec A : sig
  val q : int expr
  val r : int expr -> int expr
  val even : int -> bool
end = struct
  let q = << 41 >>
  let r x = << $x + 1 >>
  let even n = n = 0 || B.odd (n - 1)
end
and B : sig val odd : int -> bool end = struct
  let odd n = n <> 0 && A.even (n - 1)
end

let v = $(<< if B.odd 3 then 42 else 0 >>)
let w = $(<< if A.even 10 then 42 else 0 >>)

module F (X : sig val k : int end) = struct
  module rec C : sig val c : int end = struct let c = D.d + X.k end
  and D : sig val d : int end = struct let d = 40 end
  let e = $(<< C.c >>)
end

module FI = F (struct let k = 2 end)

module U $(X : sig val k : int end) = struct
  module rec C : sig val c : unit -> int end = struct
    let c () = D.d + X.k
  end
  and D : sig val d : int end = struct let d = 40 end
  let e = $(<< C.c () >>)
end

module K = struct let k = 2 end
module UI = U$(K)

let () =
  Printf.printf "%d %d %b %d %d %d %d\n" v w (A.even 10) FI.C.c FI.e
    (UI.C.c ()) UI.e
