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

(* Including or opening the application of a template reads, at compile
   time, only the compile-time components of the result.  A result with
   none has no compile-time block to read: here the template returns
   its parameter. *)
module type X = sig val x : int end
module Id $(P : X) = P
module V = struct let x = 1 end
module A = struct include Id$(V) end
module B = struct open Id$(V) let y = x + 1 end
include Id$(struct let x = 3 end)

(* A result with both kinds of component, one of them a module with no
   compile-time part. *)
module Mixed $(P : X) = struct
  let a = P.x + 10
  module N = P
  $let k = 5
end
module C = struct include Mixed$(V) let b = a + N.x + $(Expr.int k) end

let () = Printf.printf "%d %d %d %d\n" A.x B.y x C.b
