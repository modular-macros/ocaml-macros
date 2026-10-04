(* TEST
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* The matching compiler shares arms through static exceptions, whose
   labels a quotation fixes when it is compiled: two instances of one
   quoted match, nested here, must not share a label.  Before the
   labels of a built term were renamed, the native compiler failed on
   this unit with Liveness.fundecl. *)

type t = K | U of t

$let is_u o yes no = << match $o with U x -> $(yes << x >>) | _ -> $no >>

(* f (U (U z)) = U z; f (U K) = K; f K = K *)
let f : t -> t =
  $(<< fun a -> $(is_u << a >> (fun x -> is_u x (fun y -> << U $y >>) x) << a >>) >>)

let rec depth = function K -> 0 | U t -> 1 + depth t

let () =
  print_endline
    (String.concat " "
       (List.map (fun a -> string_of_int (depth (f a)))
          [ K; U K; U (U K); U (U (U K)) ]))
