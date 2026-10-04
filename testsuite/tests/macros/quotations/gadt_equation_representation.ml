(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* Quoted code is translated with the equations that it carries
   evidence of, and with no others.  Code built in the arm of a match
   that only names the type the arm refines carries no evidence, may
   be spliced outside the arm, and is translated as code that is
   polymorphic in the type is: an array of its values is not
   represented, and a parameter is not kept, as the other side of the
   equation would be. *)

type (_, _) eql = Refl : ('a, 'a) eql

let pair =
  $(let stash : type a. (a, float) eql expr -> (a -> a array) expr =
      fun r ->
        let cell = ref None in
        let _ : unit expr =
          << match $r with
             | Refl ->
                 $(cell := Some << fun (y : a) -> [| y; y |] >>;
                   << () >>) >>
        in
        Option.get !cell
    in
    stash (<< assert false >> : (string, float) eql expr))
let () = print_endline (pair "hello").(0)

let keep = ref []
let after_collection =
  $(let stash : type a. (a, int) eql expr -> (a -> a) expr =
      fun r ->
        let cell = ref None in
        let _ : unit expr =
          << match $r with
             | Refl ->
                 $(cell :=
                     Some << fun (y : a) ->
                               keep := Array.make 100_000 0 :: !keep;
                               Gc.compact ();
                               y >>;
                   << () >>) >>
        in
        Option.get !cell
    in
    stash (<< assert false >> : (string, int) eql expr))
let () =
  let s = String.make 20 'x' ^ string_of_int (Sys.opaque_identity 4) in
  let t = after_collection s in
  print_endline (if t == s then "the same string" else "another value");
  print_endline t
