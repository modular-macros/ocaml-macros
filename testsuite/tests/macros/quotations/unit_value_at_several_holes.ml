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

(* A value of the unit that several splices quote, in items and under
   functions, where the code of a splice uses the value once, several
   times or not at all, and where a value is defined between two of the
   splices. *)

let x = 20
let unused = $(ignore << x >>; << 1 >>)
let once = $(<< x + 1 >>)
let twice = $(<< x + x >>)
let y = x + 1
let both = $(<< x + y >>)
let f n = $(<< n + x >>) + $(ignore << x >>; << 0 >>)
let g n = let h m = $(<< m * x + y >>) in h n + h (n + 1)

module M = struct
  let z = x + 2
  let inner = $(<< x + y + z >>)
end

let after = $(<< M.z + M.inner + x >>)

let () =
  Printf.printf "%d %d %d %d %d %d %d\n"
    unused once twice both (f 1) (g 1) after
