(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Recursive definitions whose right-hand sides read an instance
   variable, an atomic field, an extension constructor, or bind local
   modules: a functor, a generative application, a structure with an
   expression, an anonymous recursive module.  Each is written at run
   time and in a quotation that a splice inserts. *)

class c = object val v = 1 method m = let rec l = v :: l in List.hd l end
type r = { mutable f : int [@atomic] }
let r = { f = 2 }
module G () = struct end

let rec a = let _ = [%atomic.loc r.f] in 2 :: a
let rec x = let _ = [%extension_constructor Not_found] in 3 :: x
let rec y = let module F (Y : sig end) = struct end in 4 :: y
let rec z = let module M = G () in 5 :: z
let rec w = let module M = struct ignore 0 end in 6 :: w
let rec u = let module rec _ : sig end = struct end in 7 :: u

let () =
  List.iter (Printf.printf "%d ")
    [(new c)#m; List.hd a; List.hd x; List.hd y; List.hd z; List.hd w;
     List.hd u];
  print_newline ()

let a = $(<< let rec a = let _ = [%atomic.loc r.f] in 2 :: a in List.hd a >>)
let x =
  $(<< let rec x = let _ = [%extension_constructor Not_found] in 3 :: x in
       List.hd x >>)
let y =
  $(<< let rec y = let module F (Y : sig end) = struct end in 4 :: y in
       List.hd y >>)
let z = $(<< let rec z = let module M = G () in 5 :: z in List.hd z >>)
let w =
  $(<< let rec w = let module M = struct ignore 0 end in 6 :: w in
       List.hd w >>)
let u =
  $(<< let rec u = let module rec _ : sig end = struct end in 7 :: u in
       List.hd u >>)

let () =
  List.iter (Printf.printf "%d ") [a; x; y; z; w; u];
  print_newline ()
