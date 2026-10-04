(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The code that a top-level splice builds names a component of a
   structure under an identity constraint.  In native code the
   components of such a structure are stored in the block of the unit,
   as those of a structure without a constraint are, and the code reads
   them there. *)

module D : sig val x : int val y : int end = struct
  let x = 1
  let y = $(<< x + 1 >>)
end

module N : sig module D : sig val x : int end val z : int end = struct
  module D : sig val x : int end = struct let x = 5 end
  let z = $(<< D.x + 1 >>)
end

let w = $(<< D.y + N.z >>)

let () = Printf.printf "%d %d %d\n" D.y N.z w
