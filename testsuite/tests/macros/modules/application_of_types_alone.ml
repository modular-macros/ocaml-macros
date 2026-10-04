(* TEST
 expect;
*)

(* A functor application is refused in compile-time code whatever its
   result holds, here a type alone: bound, opened, included or packed.
   A path to a module made at run time may be bound or opened there for
   its types. *)

module F (X : sig end) = struct type t = int end
module G () = struct type t = int end
module type S = sig type t end
module N = struct type t = int let x = 1 end
;;
[%%expect{|
module F : (X : sig end) -> sig type t = int end
module G : () -> sig type t = int end
module type S = sig type t end
module N : sig type t = int val x : int end
|}]

$let n = let module W = F (struct end) in 0
;;
[%%expect{|
Line 1, characters 24-38:
1 | $let n = let module W = F (struct end) in 0
                            ^^^^^^^^^^^^^^
Error: This module expression cannot be evaluated in compile-time
       code (the body of a generator or of a splice):
       only a module from a compile-time library,
       an unpacked compile-time package, or a literal structure can be.
|}]

$let n = let module W = G () in 0
;;
[%%expect{|
Line 1, characters 24-25:
1 | $let n = let module W = G () in 0
                            ^
Error: This module expression cannot be evaluated in compile-time
       code (the body of a generator or of a splice):
       only a module from a compile-time library,
       an unpacked compile-time package, or a literal structure can be.
|}]

$let n = let open F (struct end) in 0
;;
[%%expect{|
Line 1, characters 18-32:
1 | $let n = let open F (struct end) in 0
                      ^^^^^^^^^^^^^^
Error: This module expression cannot be evaluated in compile-time
       code (the body of a generator or of a splice):
       only a module from a compile-time library,
       an unpacked compile-time package, or a literal structure can be.
|}]

$let n = let module M = struct include F (struct end) end in 0
;;
[%%expect{|
Line 1, characters 39-53:
1 | $let n = let module M = struct include F (struct end) end in 0
                                           ^^^^^^^^^^^^^^
Error: This module expression cannot be evaluated in compile-time
       code (the body of a generator or of a splice):
       only a module from a compile-time library,
       an unpacked compile-time package, or a literal structure can be.
|}]

$let p = (module F (struct end) : S)
;;
[%%expect{|
Line 1, characters 17-31:
1 | $let p = (module F (struct end) : S)
                     ^^^^^^^^^^^^^^
Error: This module cannot be packed here, in compile-time code
       (the body of a generator or of a splice):
       the module is made at run time,
       so its contents are not available to build the package.
       Pack a module from a compile-time library
       (a directory given to "-I-static"),
       or build the package inside a quotation.
|}]

$let n = let open Set.Make (Int) in cardinal (singleton 1)
;;
[%%expect{|
Line 1, characters 18-32:
1 | $let n = let open Set.Make (Int) in cardinal (singleton 1)
                      ^^^^^^^^^^^^^^
Error: This module expression cannot be evaluated in compile-time
       code (the body of a generator or of a splice):
       only a module from a compile-time library,
       an unpacked compile-time package, or a literal structure can be.
|}]

$let n = let open (N : sig val x : int end) in 0
;;
[%%expect{|
Line 1, characters 18-43:
1 | $let n = let open (N : sig val x : int end) in 0
                      ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The module "N" is made at run time, so it cannot be bound
       or packed in compile-time code
       (the body of a generator or of a splice):
       its contents are not available there.
       Use a module from a compile-time library
       (a directory given to "-I-static"), or unpack a compile-time package.
|}]

$let n =
  let module W = (N : sig type t = int end) in
  let open (N : sig type t = int end) in
  ((1 : W.t) + (2 : t))
;;
[%%expect{|
$val n : int = 3
|}]
