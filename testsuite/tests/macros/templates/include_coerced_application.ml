(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* An application of a template that is included or opened under a
   signature is coerced before its components are read: the signature
   may hide a component, here an alias of a module of the argument, and
   may reorder the others. *)

module N = struct module N = struct end end

module T $(P : sig module N : sig end end) = struct
  module L = P.N
  let t = 1
  let u = 2
end

include (T$(N) : sig val t : int end)

module A = struct
  include (T$(N) : sig val u : int val t : int end)
end

module B = struct
  open (T$(N) : sig val u : int val t : int end)
  let r = 10 * t + u
end

let () = Printf.printf "%d %d %d %d\n" t A.u A.t B.r
