(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* A splice in a recursive definition of values may quote another value
   of the group under a function or a lazy of the definition: the code
   that it builds reads the value when the function is called or the
   lazy forced.  A splice that quotes nothing of the group may be in any
   position, and a splice after the group may quote any of its values. *)

type t = { v : int; next : t }

$let[..] deref (c : t expr) = << ($c).v >>

let rec f = fun n -> if n = 0 then 0 else $(<< g (n - 1) >>)
and g = fun n -> if n = 0 then 1 else f (n - 1)

let rec h = fun n -> if n = 0 then $(deref << x >>) else h (n - 1)
and x = { v = 7; next = x }

let rec l = lazy ($(<< Lazy.force m >>) + 1)
and m = lazy 2

let rec y = { v = $(<< 5 >>); next = z }
and z = { v = 6; next = y }

let after = $(<< f 3 + h 0 + x.next.v >>)

let () =
  Printf.printf "%d %d %d %d %d %d\n"
    (f 3) (h 3) (Lazy.force l) y.next.next.v z.next.v after
