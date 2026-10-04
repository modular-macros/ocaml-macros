(* TEST
 flags = "-w -a";
 {
   bytecode;
 }{
   native;
 }
*)

(* A splice in a recursive definition of values in the body of a
   template, where the compilation of the definition moves the function
   that holds the splice away from a variable that the splice quotes. *)

module U $(Y : sig val n : int end) = struct
  let rec f =
    let k = 1 in
    fun x -> if x = 0 then 0 else $(<< g (x - k) >>)
  and g = fun x -> f x + Y.n

  let rec through_splice = let k = Y.n in fun x -> $(<< x + k >>)

  let in_function n =
    let rec f = let k = Y.n in fun x -> $(<< x + k >>) in
    f n

  module G (Z : sig end) = struct
    let rec f = let k = Y.n in fun x -> $(<< x + k >>)
  end
  module H = G (struct end)

  let rec len =
    let m = List.length in
    fun l -> if l = [] then Y.n else $(<< m l >>)

  let rec x = let _ = fun () -> $(<< h 0 >>) in 1
  and h = fun n -> n + x + Y.n
end

module P = struct let n = 1 end
module Q = struct let n = 2 end
module I = U$(P)
module J = U$(Q)

let () =
  Printf.printf "%d %d %d %d %d %d\n"
    (I.f 3) (I.through_splice 41) (I.in_function 41) (I.H.f 41)
    (I.len [1; 2; 3]) (I.h 40);
  Printf.printf "%d %d %d %d %d %d\n"
    (J.f 3) (J.through_splice 41) (J.in_function 41) (J.H.f 41)
    (J.len [1; 2; 3]) (J.h 40)
