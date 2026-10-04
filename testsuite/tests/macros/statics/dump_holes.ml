(* TEST
 flags = "-c -dholes -dno-unique-ids -dno-locations";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   no-flambda;
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   compiler_reference = "${test_source_directory}/dump_holes.opt.reference";
   check-ocamlopt.byte-output;
 }
*)

(* -dholes prints the run-time term of the unit with its holes, each
   with its number, its code and its variables: the number of a hole
   precedes its code.  The holes are numbered in the order in which they
   are filled, which is not that of the source: the application of the
   template [T], written last, is the hole 0, and the field [a] has the
   hole 1 and [b] the hole 2, though the splice of [b] is written first.
   The splice of [b] quotes [y], which is the variable of its hole. *)

$let k = 20
let y = 1
type r = { a : int; b : int }
let r = { b = $(<< y + 1 >>); a = $(Expr.int k) }

module T $(P : sig val n : int end) = struct let m = P.n + 1 end
module A = struct let n = 5 end
module R = T$(A)
