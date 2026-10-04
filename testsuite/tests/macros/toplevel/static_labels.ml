(* TEST
 toplevel;
*)

(* Two nested instances of one quoted match in a phrase: the labels of
   the static exceptions of the term the phrase's compile-time part
   built are renamed, so that the instances do not share one. *)

type t = K | U of t;;
$let is_u o yes no = << match $o with U x -> $(yes << x >>) | _ -> $no >>;;
let f : t -> t =
  $(<< fun a -> $(is_u << a >> (fun x -> is_u x (fun y -> << U $y >>) x) << a >>) >>);;
let rec depth = function K -> 0 | U t -> 1 + depth t;;
List.map (fun a -> depth (f a)) [K; U K; U (U K); U (U (U K))];;
