(* TEST
 expect;
*)

(* A signature that requires a constructor the module lacks: a
   constructor of the module under a close name is suggested when it is
   of the same world, compile-time or run-time, and not otherwise. *)

type t = ..
;;
[%%expect{|
type t = ..
|}]

module M : sig exception Foo of int end = struct exception Fooo of int end
;;
[%%expect{|
Line 1, characters 42-74:
1 | module M : sig exception Foo of int end = struct exception Fooo of int end
                                              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig exception Fooo of int end
       is not included in
         sig exception Foo of int end
       The exception "Foo" is required but not provided.
       Hint:         "Fooo" is a close match.
|}]

module M : sig type t += $Foo end = struct type t += $Fooo end
;;
[%%expect{|
Line 1, characters 36-62:
1 | module M : sig type t += $Foo end = struct type t += $Fooo end
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig type t += $Fooo end
       is not included in
         sig type t += $Foo end
       The extension constructor "Foo" is required but not provided.
       Hint:                     "Fooo" is a close match.
|}]

module M : sig type t += $Foo end = struct type t += Fooo end
;;
[%%expect{|
Line 1, characters 36-61:
1 | module M : sig type t += $Foo end = struct type t += Fooo end
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig type t += Fooo end
       is not included in
         sig type t += $Foo end
       The extension constructor "Foo" is required but not provided
|}]
