(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt_byte_exit_status = "2";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* The code of a generator of the unit that one splice stores, and
   another splices, leaves the scope of the generator: the second
   splice does not name it.  Both compilers report it. *)

let u = 5
$let[..] gen () = << u + 1 >>
$let r : int expr option ref = ref None
let a = $(r := Some (gen ()); << 0 >>)
let b = $(Option.get !r)
