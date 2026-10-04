(* TEST
 flags = "-w -a";
 {
   bytecode;
 }{
   native;
 }
*)

(* A pass that runs before the holes are filled may replace a variable
   that a splice quotes by a term: the compilation of a recursive
   definition, for a function given under a local binding, for a pure
   definition that it inlines and for a constant right-hand side, and
   the translation of a class, for a variable of its environment. *)

let rec f =
  let k = 1 in
  fun x -> if x = 0 then 0 else $(<< g (x - k) >>)
and g = fun x -> f x + 1

let rec len =
  let m = List.length in
  fun l -> if l = [] then 0 else $(<< m l >>)

let rec x = let _ = fun () -> $(<< y >>) in 1
and y = [x]

let rec z = let _ = lazy $(<< List.length w >>) in 1
and w = [z]

let local k =
  let module M = struct
    class c = object method m = $(<< k + 1 >>) end
  end in
  (new M.c)#m

module F (X : sig val k : int end) = struct
  class c = object method m = $(<< X.k + 1 >>) end
end

module A = F (struct let k = 1 end)
module B = F (struct let k = 2 end)

let () =
  Printf.printf "%d %d %d %d %d %d %d\n"
    (f 3) (len [1; 2; 3]) (x + List.hd y) (z + List.hd w) (local 41)
    (new A.c)#m (new B.c)#m
