(* TEST
 expect;
*)

(* The toplevel prints the variables that a loop and the handler of a
   pattern-matching bind, numbered where they share a name with others. *)

let a = << for i = 1 to 2 do ignore i done >>
let b = << fun i -> for i = i to 2 do ignore i done >>
;;
[%%expect{|
val a : unit expr = <code (for i 1 to 2 (ignore i))>
val b : (int -> unit) expr =
  <code (function i (for i_1 i to 2 (ignore i_1)))>
|}]

let c =
  << let (x, y) = if Sys.opaque_identity true then (1, 2) else (3, 4) in
     x + y >>
;;
[%%expect{|
val c : int expr =
  <code
    (catch
      (if (opaque 1) (let (y_1 = 2 x_1 = 1) (exit 2 x_1 y_1))
        (let (y_2 = 4 x_2 = 3) (exit 2 x_2 y_2)))
     with (2 x y) (+ x y))>
|}]
