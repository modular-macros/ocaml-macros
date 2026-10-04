(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Splices in the arms of a quoted match on a GADT whose equations
   relate the type to a polymorphic object type, a tuple, or a base
   type *)

type _ t = O : < m : 'a. 'a -> 'a > t | P : (int * bool) t | Q : int t

let h =
  $(<< fun (type a) (x : a t) ->
         match x with
         | O -> $(<< 40 >>) + 1
         | P -> $(<< 41 >>) + 1
         | Q -> $(<< 42 >>) + 1 >>)

let () = Printf.printf "%d %d %d\n" (h O) (h P) (h Q)
