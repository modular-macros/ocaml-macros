(* TEST
 flags = "-c -dlambda -dno-unique-ids -dno-locations";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   compiler_reference =
     "${test_source_directory}/gadt_equation_specialisation_dlambda.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   no-flambda;
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   compiler_reference =
     "${test_source_directory}/gadt_equation_specialisation_dlambda.ocamlopt.reference";
   check-ocamlopt.byte-output;
 }
*)

(* Quoted code is translated with the equations that it carries evidence
   of.  In the arm of a match where [a = float] holds, the code of [add]
   and [arr] uses the equation and is specialised to floats; the code of
   [gen] only names [a], carries no evidence, and is generic. *)

type (_, _) eql = Refl : ('a, 'a) eql

let f =
  $(let mk : type a. (a, float) eql expr -> (a -> float) expr = fun r ->
      << fun x -> match $r with
         | Refl ->
             let add = $(<< fun (y : a) -> y +. 1.0 >>) in
             let arr =
               $(<< fun (y : a) ->
                    let arr : a array = [| y; y |] in
                    ignore (arr.(0) +. 0.); arr >>) in
             let gen = $(<< fun (y : a) -> [| y; y |] >>) in
             (arr x).(1) +. (gen (add x)).(0) >>
    in
    mk << Refl >>)
