(* TEST *)

(* A function of a recursive definition may be given under a local
   binding, and a splice in its body may quote another function of the
   definition, as code written out there would name it. *)

let rec f =
  let k = 1 in
  fun x -> if x = 0 then 0 else $(<< g (x - k) >>)
and g = fun x -> f x + 1

let () = print_int (f 3); print_newline ()
