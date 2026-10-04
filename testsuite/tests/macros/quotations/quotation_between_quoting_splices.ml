(* TEST
 flags = "-w -a";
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

(* Code that one splice stores and another splices may mention a value
   of the unit that the second splice quotes too, and the environment
   of a generator that the second splice names too: the second splice
   is closed over them.  Both compilers accept it. *)

$let r : int expr option ref = ref None

let x = 1
let a = $(r := Some << x + 1 >>; << 0 >>)
let b = $(ignore << x >>; Option.get !r)

let u = 5
$let[..] gen () = << u + 1 >>
$let s : int expr option ref = ref None

let c = $(s := Some (gen ()); << 0 >>)
let d = $(ignore (gen ()); Option.get !s)

let () = Printf.printf "%d %d\n" b d
