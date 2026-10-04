(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* An equation of a quoted match does not hold in a splice of its arm,
   and the code of the splice is not translated as if it did: an array
   that the splice makes of a value of type [a] is not an array of
   floats where [a = float] holds in the arm, whether a quotation of
   the splice or the code of the arm after the splice uses the
   equation. *)

type (_, _) eql = Refl : ('a, 'a) eql
let lift : 'n -> 'n expr = fun _ -> << assert false >>
let same_type : 'n -> 'n expr -> unit = fun _ _ -> ()
let show b = print_endline (string_of_bool b)

(* A quotation of the splice uses the equation at the type of [y]. *)
let f : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $( (fun y -> ignore (y : a); same_type y << 1.0 >>;
           let arr = [| y |] in
           show (arr.(0) == y); << () >>) x ) >>
let _ = f << assert false >> "hello"

(* The arm uses the equation at the type of the code of the splice. *)
let g : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $( let arr = [| x |] in
        lift ((fun v -> show (v == x); v) arr.(0)) )
     |> (fun w -> ignore (w +. 1.0)) >>
let _ = g << assert false >> "hello"

let h : type a. (a, float) eql expr -> a -> unit expr = fun r x ->
  << match $r with Refl ->
     $( lift ((fun v -> show (v.(0) == x); v) [| x |]) )
     |> (fun w -> ignore (w : float array)) >>
let _ = h << assert false >> "hello"
