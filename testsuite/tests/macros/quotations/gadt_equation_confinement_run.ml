(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* The code of the arm of a quoted match, after a splice, may use the
   arm's equation on the result of the splice; the splice's own code, which
   runs before the match, is still translated without the equation: an
   array that it makes of a value of type [a] is not an array of floats
   where [a = float] holds in the arm.  Each line printed says that the
   array holds the value it was made of. *)

type (_, _) eql = Refl : ('a, 'a) eql
let lift : 'n -> 'n expr = fun _ -> << assert false >>
let check x v = print_endline (string_of_bool (v.(0) == x)); v

(* Through a tuple. *)
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $(lift (check x [| x |], 0)) |> (fun w -> ignore ((fst w).(0) +. 1.0)) >>
let _ = f << assert false >> "hello"

(* Through a record. *)
type 'x box = { v : 'x }
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $(lift { v = check x [| x |] }) |> (fun b -> ignore (b.v.(0) +. 1.0)) >>
let _ = f << assert false >> "hello"

(* Through a function. *)
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $((fun w -> lift (fun () -> w)) (check x [| x |]))
     |> (fun g -> ignore ((g ()).(0) +. 1.0)) >>
let _ = f << assert false >> "hello"

(* Through a labelled argument. *)
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     (fun ~w -> ignore (w.(0) +. 1.0)) ~w:$(lift (check x [| x |])) >>
let _ = f << assert false >> "hello"
