(* TEST
 expect;
*)

(* Quoted code whose typing uses the equation of a match arm is not
   spliced outside the arm. *)

type (_, _) eql = Refl : ('a, 'a) eql
[%%expect{|
type (_, _) eql = Refl : ('a, 'a) eql
|}]

let f =
  $(let stash : type a. (a, float) eql expr -> (a -> a array) expr =
      fun r ->
        let cell = ref None in
        let _ : unit expr =
          << match $r with
             | Refl ->
                 $(cell := Some << fun (y : a) ->
                                   let arr : a array = [| y; y |] in
                                   ignore (arr.(0) +. 0.); arr >>;
                   << () >>) >>
        in
        Option.get !cell
    in
    stash (<< assert false >> : (string, float) eql expr))
[%%expect{|
Lines 2-15, characters 4-57:
 2 | ....let stash : type a. (a, float) eql expr -> (a -> a array) expr =
 3 |       fun r ->
 4 |         let cell = ref None in
 5 |         let _ : unit expr =
 6 |           << match $r with
...
12 |         in
13 |         Option.get !cell
14 |     in
15 |     stash (<< assert false >> : (string, float) eql expr).
Error: The code built by this splice uses a type equation outside the match case where it holds.
|}]
