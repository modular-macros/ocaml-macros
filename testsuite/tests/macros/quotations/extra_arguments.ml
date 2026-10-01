(* TEST
 expect;
*)

(* A function applied to too many arguments, where the function
   contains a quotation, or is a splice, or binds a local module with a
   functor type, a functor application or a unit application *)

let x = (fun () -> ignore << 1 >>; 0) () ()
;;
[%%expect{|
Line 1, characters 8-43:
1 | let x = (fun () -> ignore << 1 >>; 0) () ()
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This function has type "unit -> int"
       It is applied to too many arguments
Line 1, characters 41-43:
1 | let x = (fun () -> ignore << 1 >>; 0) () ()
                                             ^^
  This extra argument is not expected.
|}]

let g (f : (int -> int) expr) = << $(f) 1 2 >>
;;
[%%expect{|
Line 1, characters 35-43:
1 | let g (f : (int -> int) expr) = << $(f) 1 2 >>
                                       ^^^^^^^^
Error: This function has type "int -> int"
       It is applied to too many arguments
Line 1, characters 42-43:
1 | let g (f : (int -> int) expr) = << $(f) 1 2 >>
                                              ^
  This extra argument is not expected.
|}]

module F (X : sig end) = struct end
module G () = struct end
;;
[%%expect{|
module F : (X : sig end) -> sig end
module G : () -> sig end
|}]

let x =
  (let module M : functor (X : sig end) -> sig end = F in fun () -> 0) () ()
;;
[%%expect{|
Line 2, characters 2-76:
2 |   (let module M : functor (X : sig end) -> sig end = F in fun () -> 0) () ()
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This function has type "unit -> int"
       It is applied to too many arguments
Line 2, characters 74-76:
2 |   (let module M : functor (X : sig end) -> sig end = F in fun () -> 0) () ()
                                                                              ^^
  This extra argument is not expected.
|}]

let x = (let module M = Set.Make (Int) in fun () -> 0) () ()
;;
[%%expect{|
Line 1, characters 8-60:
1 | let x = (let module M = Set.Make (Int) in fun () -> 0) () ()
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This function has type "unit -> int"
       It is applied to too many arguments
Line 1, characters 58-60:
1 | let x = (let module M = Set.Make (Int) in fun () -> 0) () ()
                                                              ^^
  This extra argument is not expected.
|}]

let x = (let module M = G () in fun () -> 0) () ()
;;
[%%expect{|
Line 1, characters 8-50:
1 | let x = (let module M = G () in fun () -> 0) () ()
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This function has type "unit -> int"
       It is applied to too many arguments
Line 1, characters 48-50:
1 | let x = (let module M = G () in fun () -> 0) () ()
                                                    ^^
  This extra argument is not expected.
|}]
