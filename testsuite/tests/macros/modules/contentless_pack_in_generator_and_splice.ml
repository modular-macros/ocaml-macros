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

(* The body of a generator and a top-level splice may pack a module of
   the unit that has no values, unpack the package and name a
   submodule, as a static binding may. *)

module M = struct
  module A = struct end
  module B = struct module C = struct end end
end
module type S = sig
  module B : sig module C : sig end end
  module A : sig end
end
module type E = sig end

$let[..] g () =
  let p = (module M : S) in
  let module N = (val p : S) in
  let _ = (module N.B.C : E) in
  << 1 >>

let a = $(g ())
let b =
  $(let p = (module M : S) in
    let module N = (val p : S) in
    let _ = (module N.B.C : E) in
    << 2 >>)

let () = Printf.printf "%d %d\n" a b
