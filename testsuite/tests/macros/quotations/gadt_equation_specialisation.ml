(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Quoted code whose typing uses the equation of the match arm where it
   lands is translated with that equation: a float addition, an array of
   floats and a comparison of floats.  Quoted code that does not use it is
   translated without it.  Code of both kinds works together on the same
   arrays and values, and gives the answers of the same program written
   without quotations, printed beside them. *)

type (_, _) eql = Refl : ('a, 'a) eql

let specialised =
  $(let mk : type a. (a, float) eql expr -> (a -> float) expr = fun r ->
      << fun x -> match $r with
         | Refl ->
             let add = $(<< fun (y : a) -> y +. 1.0 >>) in
             let arr =
               $(<< fun (y : a) ->
                    let arr : a array = [| y; y |] in
                    ignore (arr.(0) +. 0.); arr >>) in
             let cmp = $(<< fun (y : a) (z : a) -> ignore (y +. 0.); y < z >>) in
             if cmp x (add x) then (arr x).(1) +. add x else 0. >>
    in
    mk << Refl >>)

let plain_specialised x =
  let add y = y +. 1.0 in
  let arr y = [| y; y |] in
  if x < add x then (arr x).(1) +. add x else 0.

let () = Printf.printf "%g %g\n" (specialised 2.0) (plain_specialised 2.0)

let mixed =
  $(let mk : type a. (a, float) eql expr -> (float -> float) expr = fun r ->
      << fun (x : float) -> match $r with
         | Refl ->
             let mk_gen = $(<< fun (v : a) -> [| v; v |] >>) in
             let get_gen = $(<< fun (arr : a array) i -> arr.(i) >>) in
             let mk_spec = $(<< fun (v : a) -> [| v +. 1.0; v |] >>) in
             let get_spec = $(<< fun (arr : a array) i -> arr.(i) +. 0. >>) in
             let set_gen = $(<< fun (arr : a array) i (v : a) -> arr.(i) <- v >>) in
             let g = mk_gen x and s = mk_spec x in
             set_gen s 1 (get_spec g 0 +. 10.);
             get_spec g 1 +. get_gen s 0 +. get_spec s 1 >>
    in
    mk << Refl >>)

let plain_mixed (x : float) =
  let g = [| x; x |] and s = [| x +. 1.0; x |] in
  s.(1) <- g.(0) +. 10.;
  g.(1) +. s.(0) +. s.(1)

let () = Printf.printf "%g %g\n" (mixed 2.5) (plain_mixed 2.5)
